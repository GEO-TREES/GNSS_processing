# Field base-station positions from a nearby CORS (Part 1a of the protocol)

#' Coordinates of a CORS (continuously operating reference station)
#'
#' Describes the published position of a CORS, for [cors_static()]. CORS
#' coordinates are published in a reference frame (e.g. ITRF2020, IGS20 or
#' SIRGAS) at a reference epoch, often with a station velocity. Because
#' tectonic plates move by centimetres per year, the position is propagated to
#' the date of the observations before use.
#'
#' Give either Cartesian coordinates (`x`, `y`, `z`) or geodetic coordinates
#' (`lat`, `lon`, `height`, on the GRS80 ellipsoid). Velocities are Cartesian
#' (`vx`, `vy`, `vz`) or local (`ve`, `vn`, `vu`), in metres per year.
#'
#' The coordinates must be those of the point the CORS's RINEX antenna height
#' refers to (usually the antenna reference point, ARP, if the RINEX header
#' gives an antenna height of 0). Check the station's log or coordinate sheet.
#'
#' @param name Station name, e.g. `"ABCD"`.
#' @param x,y,z Cartesian (ECEF) coordinates (m).
#' @param lat,lon,height Geodetic latitude and longitude (decimal degrees) and
#'   ellipsoidal height (m), as an alternative to `x`, `y`, `z`.
#' @param frame Reference frame of the coordinates, e.g. `"ITRF2020"`.
#' @param epoch Reference epoch of the coordinates as a decimal year, e.g.
#'   `2015.0`. `NA` if unknown, in which case no velocity is applied.
#' @param vx,vy,vz Station velocity (m/yr), Cartesian.
#' @param ve,vn,vu Station velocity (m/yr), east, north and up; used if `vx`,
#'   `vy`, `vz` are not given.
#'
#' @return A one-row data frame.
#'
#' @seealso [cors_static()]
#'
#' @examples
#' cors_position("ABCD", x = 1111111.111, y = -6111111.111, z = 1011111.111,
#'   frame = "ITRF2020", epoch = 2020.0, ve = 0.02, vn = 0.01, vu = 0)
#'
#' @export
cors_position <- function(name, x = NULL, y = NULL, z = NULL,
                          lat = NULL, lon = NULL, height = NULL,
                          frame = NA_character_, epoch = NA_real_,
                          vx = NULL, vy = NULL, vz = NULL,
                          ve = 0, vn = 0, vu = 0) {
  if (!is.null(x)) {
    stopifnot(is.numeric(x), is.numeric(y), is.numeric(z))
    xyz <- c(x, y, z)
  } else if (!is.null(lat)) {
    stopifnot(is.numeric(lat), is.numeric(lon), is.numeric(height))
    xyz <- llh2ecef(lat, lon, height)
  } else {
    stop("Give `x`, `y`, `z` or `lat`, `lon`, `height`")
  }
  if (!is.null(vx)) {
    v <- c(vx, vy, vz)
  } else {
    llh <- ecef2llh(xyz)
    v <- enu2ecef_vec(c(ve, vn, vu), llh[1], llh[2])
  }
  data.frame(station = as.character(name), x_m = xyz[1], y_m = xyz[2], z_m = xyz[3],
    vx_m_yr = v[1], vy_m_yr = v[2], vz_m_yr = v[3],
    reference_frame = as.character(frame), ref_epoch = as.numeric(epoch),
    stringsAsFactors = FALSE)
}


#' Position a field base station from a nearby CORS
#'
#' Processes the field base station's RINEX observations against a nearby
#' CORS (static PPK, with the field base as the "rover" and the CORS as the
#' base), using RTKLIB-EX through [rtk_static()]. This is Part 1a of the
#' GEO-TREES protocol, an alternative to CSRS-PPP (Part 1b) when a CORS is
#' close. Read the result with [pos_base_position()] and use it as the
#' `base_position` for the rover points.
#'
#' @section Which to use, CORS or CSRS-PPP?:
#' A CORS baseline is only better than CSRS-PPP when it is short. Up to about
#' 10 km, ambiguities can be fixed and the result is usually accurate to a
#' few centimetres, provided the CORS coordinates are good. Beyond 10 km
#' (`long_baseline`), atmospheric errors no longer cancel; the troposphere
#' and ionosphere are estimated and ambiguities are rarely fixed, and above
#' 20 to 30 km CSRS-PPP of a long (several-hour) field-base session is
#' usually as good or better. When in doubt, do both and compare.
#'
#' @section CORS coordinates:
#' The position is only as good as the CORS coordinates. Use the station's
#' published coordinates in a global frame (ITRF, IGS or SIRGAS) with their
#' reference epoch and velocity ([cors_position()]); they are propagated to
#' the middle of the field base's observations. The approximate position in a
#' RINEX header is usually the receiver's own estimate, which can be metres
#' off, and should not be used.
#'
#' @section Data:
#' CORS RINEX files are often Hatanaka-compressed (`.crx`, `.YYd`); convert
#' them with `crx2rnx` (RNXCMP) first. Gzipped files can be used directly.
#' Daily CORS files at 1 Hz are large; `interval` (30 s by default) thins
#' both files to keep processing fast with no loss of accuracy for a
#' several-hour static session.
#'
#' @param field Field base-station RINEX observation file(s).
#' @param cors CORS RINEX observation file(s): one, or one per `field` file,
#'   covering the same time.
#' @param cors_position The CORS coordinates, from [cors_position()].
#' @param nav Path(s) to the navigation (ephemeris) RINEX file(s), normally
#'   the one that comes with the CORS data or the one recorded by the field
#'   base-station.
#' @param out_dir Output folder; `NULL` uses a `cors` folder next to each
#'   field file.
#' @param interval Processing interval (s).
#' @param antenna Field base receiver model, or its L1 phase-centre offset (m),
#'   as in [rtk_static()].
#' @param cors_antenna L1 phase-centre offset of the CORS antenna above the
#'   point its coordinates refer to (m). Defaults to 0 with a message, since
#'   it differs between antenna models; better, give an ANTEX file as `antex`
#'   (e.g. the IGS `igs20.atx`), which covers both antennas if their types
#'   are in the RINEX headers.
#' @param antex Optional ANTEX file; see [rtk_static()].
#' @param long_baseline Use long-baseline settings (estimated troposphere and
#'   ionosphere, continuous ambiguity resolution without GLONASS)? `NULL`
#'   (default) uses them if the baseline is longer than 10 km.
#' @param ... Further arguments to [rtk_static()], e.g. `options`,
#'   `overwrite` or `quiet`.
#'
#' @return The paths of the `.pos` files, named by field file, invisibly.
#'
#' @seealso [pos_base_position()], [cors_position()], [csrs_ppp()]
#'
#' @examples
#' \dontrun{
#' cors <- cors_position("ABCD", x = ..., y = ..., z = ..., frame = "ITRF2020",
#'   epoch = 2020.0, ve = ..., vn = ..., vu = ...)
#' pos <- cors_static("base/Reach_base_raw_20260101120000.26O",
#'   cors = "cors/ABCD0010.26o", cors_position = cors,
#'   nav = "cors/ABCD0010.26p")
#' base <- pos_base_position(pos)
#' rtk_static(rover_files, "base/Reach_base_raw_20260101120000.26O", base_position = base,
#'   nav = "base/Reach_base_raw_20260101120000.26P")
#' }
#'
#' @export
cors_static <- function(field, cors, cors_position, nav, out_dir = NULL,
                        interval = 30, antenna = "RS4", cors_antenna = NULL,
                        antex = NULL, long_baseline = NULL, ...) {
  dots <- list(...)
  for (a in c("filter", "base_antenna", "rover", "base", "base_position")) {
    if (!is.null(dots[[a]])) stop("`", a, "` is set by cors_static()")
  }
  if (!is.data.frame(cors_position) || !all(c("x_m", "y_m", "z_m") %in% names(cors_position))) {
    stop("`cors_position` must come from cors_position()")
  }
  if (missing(nav) || is.null(nav) || !length(nav)) {
    stop("Give `nav`: the navigation file(s), normally the one that comes ",
      "with the CORS data or the one recorded by the field base-station")
  }
  n <- length(field)
  if (length(cors) == 1) cors <- rep(cors, n)
  if (length(cors) != n) stop("`cors` must have length 1 or the length of `field`")
  if (nrow(cors_position) == 1) cors_position <- cors_position[rep(1, n), , drop = FALSE]
  check_exists(c(field, cors))
  if (is.null(cors_antenna)) {
    if (is.null(antex)) {
      message("Assuming a CORS antenna phase-centre offset of 0; give ",
        "`cors_antenna` or an `antex` file to correct the height.")
    }
    cors_antenna <- 0
  }

  out <- character(n)
  for (i in seq_len(n)) {
    fh <- read_rinex_header(field[i])
    ch <- read_rinex_header(cors[i])
    mid <- if (!is.na(fh$first_obs) && !is.na(fh$last_obs)) {
      fh$first_obs + (fh$last_obs - fh$first_obs) / 2
    } else {
      ch$first_obs
    }
    bp <- propagate_cors(cors_position[i, ], mid)

    base_len <- if (!anyNA(fh$approx_xyz) && all(fh$approx_xyz != 0)) {
      sqrt(sum((fh$approx_xyz - llh2ecef(bp$lat_deg, bp$lon_deg, bp$ellipse_height_m))^2))
    } else {
      NA_real_
    }
    long <- if (is.null(long_baseline)) isTRUE(base_len > 10000) else long_baseline
    if (is.na(base_len) && is.null(long_baseline)) {
      message("Baseline length unknown (no approximate position in ", field[i],
        "); using short-baseline settings")
    }

    args <- c(list(rover = field[i], base = cors[i], base_position = bp, nav = nav,
      out_dir = if (is.null(out_dir)) file.path(dirname(field[i]), "cors") else out_dir,
      antenna = antenna, base_antenna = cors_antenna, antex = antex,
      filter = "combined", interval = interval), dots)
    if (long) {
      args$ar_mode <- if (is.null(dots$ar_mode)) "continuous" else dots$ar_mode
      args$glo_ar_mode <- if (is.null(dots$glo_ar_mode)) "off" else dots$glo_ar_mode
      args$options <- utils::modifyList(
        list("pos1-ionoopt" = "est-stec", "pos1-tropopt" = "est-ztd"),
        if (is.null(dots$options)) list() else dots$options)
    }
    out[i] <- do.call(rtk_static, args)
  }
  names(out) <- field
  invisible(out)
}


#' Base-station position from a static solution
#'
#' Turns a static `.pos` solution of a field base station, e.g. from
#' [cors_static()] or from Emlid Studio processing against a CORS, into a
#' base position for [rtk_static()] and [pos2loc()], in the same form as
#' [read_csrs_sum()].
#'
#' The position is the median of the fixed epochs ([pos2loc()] with
#' `method = "fixed_median"`) if the solution is reliable, otherwise the final
#' epoch, with a warning. The uncertainties are the standard deviations of the
#' fixed epochs (reliable solutions) or the formal ones. For a base station a
#' looser `reliable_sd_m` than for rover points is reasonable, as fixed
#' epochs over several hours vary with the atmosphere.
#'
#' @param pos Path(s) to `.pos` files, one per field base session.
#' @param reliable_sd_m,reliable_fix_pct Reliability thresholds; see
#'   [pos2loc()].
#'
#' @return A data frame, one row per file, with the columns of
#'   [read_csrs_sum()] that apply (`lat_deg`, `lon_deg`, `ellipse_height_m`,
#'   their UTM equivalents and standard deviations, `reference_frame`,
#'   `coordinate_epoch`, `base_position_source`, ...) plus `reliable`.
#'
#' @seealso [cors_static()]
#'
#' @export
pos_base_position <- function(pos, reliable_sd_m = 0.1, reliable_fix_pct = 25) {
  rows <- lapply(pos, function(f) {
    res <- pos2loc(f, method = "fixed_median", reliable_sd_m = reliable_sd_m,
      reliable_fix_pct = reliable_fix_pct)
    if (!isTRUE(res$summary$rover_reliable)) {
      # Final epoch of the session
      res <- pos2loc(f, method = "last_q", quality = q_labels,
        reliable_sd_m = reliable_sd_m, reliable_fix_pct = reliable_fix_pct)
    }
    s <- res$summary
    if (!isTRUE(s$rover_reliable)) {
      warning(basename(f), ": no reliable fixed solution (", s$rover_reliability,
        "); using the final epoch. Check against CSRS-PPP.", call. = FALSE)
    }
    ll <- sf::st_coordinates(sf::st_transform(sf::st_sfc(
      sf::st_point(c(s$rover_easting_utm_m, s$rover_northing_utm_m)), crs = s$crs_epsg), 4326))
    h <- if (is.na(s$rover_ellipse_height_m)) s$rover_elevation_m else s$rover_ellipse_height_m
    hdr <- attr(read_pos(f), "pos_header")
    src <- if (!is.na(hdr$base_source)) hdr$base_source else "CORS"
    data.frame(
      station = tools::file_path_sans_ext(basename(f)),
      lat_deg = ll[1, "Y"], lon_deg = ll[1, "X"],
      easting_utm_m = s$rover_easting_utm_m, northing_utm_m = s$rover_northing_utm_m,
      ellipse_height_m = h,
      easting_sd_m = s$rover_easting_rms_m, northing_sd_m = s$rover_northing_rms_m,
      height_sd_m = s$rover_elevation_rms_m,
      crs_name = s$crs_name, crs_epsg = s$crs_epsg,
      reference_frame = s$reference_frame, coordinate_epoch = s$coordinate_epoch,
      start_time = s$rover_start_time, end_time = s$rover_end_time,
      base_position_source = paste0("Static baseline to ", src, ", ",
        s$processing_software),
      processing_mode = "Static baseline",
      reliable = s$rover_reliable,
      file = f, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out
}


# Geodesy helpers (GRS80) ---------------------------------------------------------

grs80 <- list(a = 6378137, f = 1 / 298.257222101)

llh2ecef <- function(lat, lon, h) {
  e2 <- grs80$f * (2 - grs80$f)
  p <- lat * pi / 180
  l <- lon * pi / 180
  N <- grs80$a / sqrt(1 - e2 * sin(p)^2)
  c((N + h) * cos(p) * cos(l), (N + h) * cos(p) * sin(l), (N * (1 - e2) + h) * sin(p))
}

ecef2llh <- function(xyz) {
  e2 <- grs80$f * (2 - grs80$f)
  lon <- atan2(xyz[2], xyz[1])
  p <- sqrt(xyz[1]^2 + xyz[2]^2)
  lat <- atan2(xyz[3], p * (1 - e2))
  for (k in 1:10) {
    N <- grs80$a / sqrt(1 - e2 * sin(lat)^2)
    h <- p / cos(lat) - N
    lat <- atan2(xyz[3], p * (1 - e2 * N / (N + h)))
  }
  N <- grs80$a / sqrt(1 - e2 * sin(lat)^2)
  c(lat * 180 / pi, lon * 180 / pi, p / cos(lat) - N)
}

enu2ecef_vec <- function(enu, lat, lon) {
  p <- lat * pi / 180
  l <- lon * pi / 180
  R <- rbind(c(-sin(l), -sin(p) * cos(l), cos(p) * cos(l)),
    c(cos(l), -sin(p) * sin(l), cos(p) * sin(l)),
    c(0, cos(p), sin(p)))
  as.vector(R %*% enu)
}

# CORS position at time t, as a base_position data frame
propagate_cors <- function(cp, t) {
  t_dec <- if (is.na(t)) NA_real_ else decimal_year(t)
  if (is.na(t_dec) && !is.na(cp$ref_epoch) &&
    any(c(cp$vx_m_yr, cp$vy_m_yr, cp$vz_m_yr) != 0)) {
    warning("No observation times in the RINEX headers; CORS position not ",
      "propagated from its reference epoch", call. = FALSE)
  }
  dt <- if (is.na(cp$ref_epoch) || is.na(t_dec)) 0 else t_dec - cp$ref_epoch
  xyz <- c(cp$x_m, cp$y_m, cp$z_m) + dt * c(cp$vx_m_yr, cp$vy_m_yr, cp$vz_m_yr)
  llh <- ecef2llh(xyz)
  src <- paste0("CORS ", cp$station,
    if (!is.na(cp$reference_frame)) paste0(" (", cp$reference_frame,
      if (!is.na(cp$ref_epoch)) paste0(" epoch ", cp$ref_epoch), ")"))
  data.frame(lat_deg = llh[1], lon_deg = llh[2], ellipse_height_m = llh[3],
    base_position_source = src, reference_frame = cp$reference_frame,
    coordinate_epoch = round(if (is.na(cp$ref_epoch) || is.na(t_dec)) cp$ref_epoch else t_dec, 4),
    stringsAsFactors = FALSE)
}
