# Columns of the GEO-TREES GNSS point format, in order
geotrees_cols <- c("site_id", "plot_id", "point_id", "measurement_date",
  "corner", "x_rel_m", "y_rel_m", "rover_easting_utm_m", "rover_northing_utm_m",
  "rover_elevation_m", "rover_ellipse_height_m", "rover_easting_rms_m",
  "rover_northing_rms_m", "rover_elevation_rms_m", "rover_lateral_rms_m",
  "rover_antenna_height_m", "rover_start_time", "rover_end_time",
  "rover_sample_n", "rover_model", "rover_pdop", "rover_gdop",
  "base_easting_utm_m", "base_northing_utm_m", "base_elevation_m",
  "base_ellipse_height_m", "base_model", "crs_name", "crs_epsg",
  "rover_satellite_n", "geoid_model", "rover_solution_status")

# Proposed additions to the format, output after the columns above
geotrees_extra_cols <- c("rover_sample_used_n", "rover_fix_pct",
  "rover_float_pct", "rover_single_pct", "rover_last_fix_to_end_s",
  "rover_final_fix_run_s", "rover_settling_lateral_m",
  "rover_settling_vertical_m", "rover_fix_n", "rover_fix_lateral_sd_m",
  "rover_fix_vertical_sd_m", "rover_reliable", "rover_reliability",
  "position_method", "base_id",
  "base_position_source", "base_antenna_height_m", "baseline_length_m",
  "reference_frame", "coordinate_epoch", "processing_software")


# Summarise one file to a single position ------------------------------------------

summarise_pos <- function(x, epsg, header, pos_file, method, quality,
                          min_run_s, window_min, settle_min, rel) {
  ortho <- header$height_type == "orthometric"
  has_base <- !is.na(header$ref_lat)
  sess <- session_info(pos_file, header)
  t <- as.numeric(x$datetime)

  start <- if (!is.na(header$obs_start)) header$obs_start else to_utc(min(x$datetime), x$time_system[1])
  end <- if (!is.na(header$obs_end)) header$obs_end else to_utc(max(x$datetime), x$time_system[1])

  sel <- select_epochs(x, method, quality, min_run_s, window_min, rel)
  used <- x[sel$idx, , drop = FALSE]

  if (sel$median) {
    # Median of the fixed epochs; uncertainty is their observed scatter
    E <- stats::median(used$x_utm)
    N <- stats::median(used$y_utm)
    H <- stats::median(used$height.m.)
    sde <- rel$sd_e
    sdn <- rel$sd_n
    sdu <- rel$sd_u
  } else {
    # Position and formal uncertainty: the selected epoch's own values, or for
    # the mean, the RMS of the averaged epochs' values
    E <- mean(used$x_utm)
    N <- mean(used$y_utm)
    H <- mean(used$height.m.)
    sde <- rms(used$sde.m.)
    sdn <- rms(used$sdn.m.)
    sdu <- rms(used$sdu.m.)
  }

  # Fix timing
  runs <- fix_runs(x)
  last_fix <- if (any(x$Q == 1)) max(which(x$Q == 1)) else NA_integer_

  # Settling: largest deviation from the position of epochs of the same
  # quality in the settle_min minutes up to the last epoch used
  t_sel <- max(t[sel$idx])
  win <- which(t >= t_sel - settle_min * 60 & t <= t_sel & x$Q %in% unique(used$Q))
  settle_lat <- max(sqrt((x$x_utm[win] - E)^2 + (x$y_utm[win] - N)^2))
  settle_vert <- max(abs(x$height.m.[win] - H))

  # Base station position, projected to the same CRS as the rover
  base_xy <- c(NA_real_, NA_real_)
  if (has_base) {
    base_xy <- st_coordinates(st_transform(
      st_sfc(st_point(c(header$ref_lon, header$ref_lat)), crs = 4326), epsg))[1, ]
  }

  pct <- function(qv) 100 * mean(x$Q == qv)

  data.frame(
    site_id = NA_character_,
    plot_id = NA_character_,
    point_id = NA_character_,
    measurement_date = format(start, "%Y-%m-%d", tz = "UTC"),
    corner = NA,
    x_rel_m = NA_real_,
    y_rel_m = NA_real_,
    rover_easting_utm_m = E,
    rover_northing_utm_m = N,
    rover_elevation_m = if (ortho) H else NA_real_,
    rover_ellipse_height_m = if (!ortho) H else NA_real_,
    rover_easting_rms_m = sde,
    rover_northing_rms_m = sdn,
    rover_elevation_rms_m = sdu,
    rover_lateral_rms_m = sqrt(sde^2 + sdn^2),
    rover_antenna_height_m = sess$rover_antenna_height,
    rover_start_time = start,
    rover_end_time = end,
    rover_sample_n = nrow(x),
    rover_model = sess$rover_model,
    rover_pdop = NA_real_,
    rover_gdop = NA_real_,
    base_easting_utm_m = unname(base_xy[1]),
    base_northing_utm_m = unname(base_xy[2]),
    base_elevation_m = if (has_base && ortho) header$ref_height else NA_real_,
    base_ellipse_height_m = if (has_base && !ortho) header$ref_height else NA_real_,
    base_model = sess$base_model,
    crs_name = paste("UTM", epsg_label(epsg)),
    crs_epsg = as.integer(epsg),
    rover_satellite_n = as.integer(round(stats::median(used$ns))),
    geoid_model = NA_character_,
    rover_solution_status = solution_status(used$Q, header$pos_mode, has_base),

    # Proposed additions to the format
    rover_sample_used_n = nrow(used),
    rover_fix_pct = pct(1),
    rover_float_pct = pct(2),
    rover_single_pct = pct(5),
    rover_last_fix_to_end_s = if (is.na(last_fix)) NA_real_ else max(t) - t[last_fix],
    rover_final_fix_run_s = if (nrow(runs)) runs$dur[nrow(runs)] else NA_real_,
    rover_settling_lateral_m = settle_lat,
    rover_settling_vertical_m = settle_vert,
    rover_fix_n = rel$n,
    rover_fix_lateral_sd_m = rel$sd_lat,
    rover_fix_vertical_sd_m = rel$sd_u,
    rover_reliable = rel$reliable,
    rover_reliability = rel$reason,
    position_method = sel$method,
    base_id = sess$base_id,
    base_position_source = header$base_source,
    base_antenna_height_m = sess$base_antenna_height,
    baseline_length_m = if (has_base) {
      sqrt((E - base_xy[1])^2 + (N - base_xy[2])^2 + (H - header$ref_height)^2)
    } else {
      NA_real_
    },
    reference_frame = if (!is.na(header$ref_frame)) header$ref_frame else header$frame,
    coordinate_epoch = round(decimal_year(start + (end - start) / 2), 4),
    processing_software = software_name(header$program),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
}


# Main workflow -------------------------------------------------------------------

#' Point positions from static GNSS solutions in the GEO-TREES format
#'
#' Reads Emlid Studio (or RTKLIB) static "all solutions" `.pos` files and
#' derives one position per file, returned in the GEO-TREES GNSS point format
#' with diagnostics of solution quality.
#'
#' @section Background:
#' In static processing each line of an all-solutions `.pos` file is the
#' filter's running estimate of one fixed position, converging over the
#' session. Lines are not independent measurements, so simple averaging mixes
#' converged and unconverged estimates.
#'
#' @section Reliability:
#' The standard deviations an engine reports for each epoch (`sdn`, `sde`,
#' `sdu`) are formal: they assume the integer ambiguities are right, and stay
#' at centimetres even after a false fix. Under forest canopy, false fixes are
#' common, and different engines (Emlid Studio, RTKLIB) can then disagree by
#' metres. `pos2loc()` therefore judges each point by the scatter of its fixed
#' epochs, which is a measured precision. A point is reliable if at least
#' `reliable_fix_pct` % of epochs are fixed and the fixed epochs' lateral and
#' vertical standard deviations are both at most `reliable_sd_m`. Columns
#' `rover_fix_n`, `rover_fix_lateral_sd_m`, `rover_fix_vertical_sd_m`,
#' `rover_reliable` and `rover_reliability` (the reason) report this.
#'
#' For unreliable points no single solution can be trusted at the decimetre
#' level, and the uncertainty reported by the engine is not a measure of
#' accuracy. Different engines or settings use the same observations, so
#' agreement between them is not independent evidence either. Keep such
#' points flagged, and re-survey them, exclude them or give them less weight
#' when fitting the plot polygon.
#'
#' @section Methods:
#' \describe{
#'   \item{`"auto"`}{The default. For reliable points (see Reliability), the
#'     median of the fixed epochs, with their standard deviations as the
#'     uncertainty (`rover_*_rms_m`). For other points, the final epoch of the
#'     session, flagged as unreliable.}
#'   \item{`"fixed_median"`}{Median of the fixed epochs, with their standard
#'     deviations as the uncertainty, whether or not the point is reliable.}
#'   \item{`"emlid"`}{Last epoch of the best solution quality present (fix,
#'     else float, else single). Reproduces Emlid Studio's best solution.}
#'   \item{`"last_q"`}{Last epoch whose quality is in `quality`.}
#'   \item{`"stable"`}{Last epoch of the final continuous run, lasting at least
#'     `min_run_s` seconds, of the best type in `quality` that has such a run.
#'     With the default `quality = c("fix", "float")`: the last stable fix,
#'     otherwise the last stable float. Guards against brief or false fixes.
#'     If no run is long enough, uses the longest run of the best type in
#'     `quality` present (the method label records its length).}
#'   \item{`"mean"`}{Mean of epochs whose quality is in `quality`, optionally
#'     only over the last `window_min` minutes of the session.}
#' }
#' If a method finds no suitable epochs it falls back to the next quality
#' (fix, then float, then single); the `position_method` column records this.
#'
#' @section Reproducing Emlid Studio's best solution:
#' Emlid Studio's "best solution" `.pos` output is a copy of one epoch of the
#' all-solutions output: the last epoch of the best quality present. These
#' options reproduce it exactly:
#' \itemize{
#'   \item `method = "emlid"` (any `quality`)
#'   \item `method = "last_q", quality = "fix"`
#'   \item `method = "stable", min_run_s = 0` (with `"fix"` in `quality`, as
#'     by default)
#' }
#'
#' @section Output columns:
#' `summary` has one row per file. Its first columns follow the GEO-TREES GNSS
#' point format, described in
#' `system.file("extdata", "pt_cols.csv", package = "geotreesgnss")`. Columns
#' that cannot be derived from the `.pos` file (e.g. `site_id`, `plot_id`,
#' `point_id`, `x_rel_m`, `y_rel_m`, `corner`) are `NA`, to be filled in by the
#' user. Receiver models and antenna heights are read from the RINEX files
#' named in the `.pos` header, if they can be found. For `.pos` files
#' from [rtk_static()], `base_position_source` and `reference_frame` come from
#' the base position used (e.g. CSRS-PPP, ITRF20); otherwise they are `NA` and
#' the frame named in the `.pos` file. Then come `file_id` (the
#' file's path relative to the folder all input files share, without the
#' extension) and `file`.
#'
#' @param paths Character vector of all-solutions `.pos` files.
#' @param method `"auto"`, `"fixed_median"`, `"emlid"`, `"last_q"`,
#'   `"stable"` or `"mean"`; see Methods.
#' @param quality Solution types used by `"last_q"`, `"stable"` and `"mean"`;
#'   any of `"fix"`, `"float"`, `"sbas"`, `"dgps"`, `"single"`, `"ppp"`.
#' @param min_run_s Minimum length (s) of a continuous run of one solution
#'   type, for `"stable"`. 0 accepts any run, which reproduces Emlid Studio's
#'   best solution when `"fix"` is in `quality`.
#' @param window_min For `"mean"`, average only the last `window_min` minutes
#'   of the session. `NULL` (default) uses the whole session.
#' @param settle_min Window (minutes) for the settling diagnostic.
#' @param base_position Optional base-station position the files were
#'   processed with: a data frame from [read_csrs_sum()] or
#'   [read_auspos_snx()] (one row, or one per file), or path(s) to the `.sum` or
#'   `.SNX` file(s). Use it for `.pos` files from Emlid Studio, which do not
#'   record where the base position came from: it fills in
#'   `base_position_source` and `reference_frame`, and warns if the base
#'   position in a `.pos` header differs from it by more than 1 cm (e.g.
#'   coordinates rounded when typed into Emlid Studio).
#' @param reliable_sd_m Largest lateral and vertical standard deviation (m) of
#'   the fixed epochs for a point to count as reliable.
#' @param reliable_fix_pct Smallest percentage of fixed epochs for a point to
#'   count as reliable.
#' @param epsg EPSG code of the projected CRS used for all files. `NULL`
#'   (default) uses the UTM zone of the mean position of all files.
#'
#' @return An object of class `pos2loc`: a list with
#'   \describe{
#'     \item{`summary`}{Data frame, one row per file; see Output columns.}
#'     \item{`epochs`}{Data frame of every epoch read, with projected
#'       coordinates (`x_utm`, `y_utm`) and `selected` marking the epoch(s)
#'       used for the position.}
#'   }
#'   Printing it shows a compact summary.
#'
#' @seealso [plot_convergence()] and the other plotting functions;
#'   [read_csrs_sum()] and [read_auspos_snx()] for base-station coordinates.
#'
#' @examples
#' files <- list.files(system.file("extdata", "example_site", package = "geotreesgnss"),
#'   pattern = "\\.pos$", recursive = TRUE, full.names = TRUE)
#' files <- files[grepl("all_solutions", files)]
#'
#' res <- pos2loc(files)
#' res
#' res$summary[, c("file_id", "rover_reliable", "rover_reliability")]
#'
#' # Emlid Studio's best solution
#' pos2loc(files, method = "emlid")
#'
#' # Last fix (or float) held for at least 2 minutes
#' pos2loc(files, method = "stable", min_run_s = 120)
#'
#' # Mean of fixed epochs in the last 5 minutes
#' pos2loc(files, method = "mean", quality = "fix", window_min = 5)
#'
#' @export
pos2loc <- function(paths,
                    method = c("auto", "fixed_median", "emlid", "last_q",
                      "stable", "mean"),
                    quality = c("fix", "float"),
                    min_run_s = 120,
                    window_min = NULL,
                    settle_min = 10,
                    epsg = NULL,
                    base_position = NULL,
                    reliable_sd_m = 0.05,
                    reliable_fix_pct = 25) {

  method <- match.arg(method)
  quality <- match.arg(quality, q_labels, several.ok = TRUE)
  stopifnot(is.numeric(min_run_s), min_run_s >= 0,
    is.null(window_min) || (is.numeric(window_min) && window_min > 0),
    is.numeric(settle_min), settle_min >= 0,
    is.numeric(reliable_sd_m), reliable_sd_m > 0,
    is.numeric(reliable_fix_pct), reliable_fix_pct >= 0, reliable_fix_pct <= 100)

  # Check files
  if (any(dir.exists(paths))) {
    stop("pos2loc takes .pos files, not folders: ",
      paste(paths[dir.exists(paths)], collapse = ", "))
  }
  missing <- !file.exists(paths)
  if (any(missing)) warning("Not found: ", paste(paths[missing], collapse = ", "))
  files <- unique(paths[!missing])
  if (length(files) == 0) stop("No .pos files found")

  # Read
  pos_list <- lapply(files, function(f) {
    tryCatch(read_pos(f), error = function(e) {
      warning(conditionMessage(e))
      NULL
    })
  })
  ok <- !vapply(pos_list, is.null, logical(1))
  if (any(!ok)) message("Skipped ", sum(!ok), " unreadable/empty file(s)")
  files <- files[ok]
  pos_list <- pos_list[ok]
  if (length(pos_list) == 0) stop("No readable .pos files")
  file_ids <- relative_ids(files)

  one_epoch <- vapply(pos_list, nrow, integer(1)) == 1
  if (any(one_epoch)) {
    warning("These files have a single epoch, so are probably best-solution ",
      "files rather than all-solutions files:\n",
      paste0("  ", files[one_epoch], collapse = "\n"))
  }

  # One projected CRS for the whole run, so points are directly comparable
  if (is.null(epsg)) {
    all_lon <- unlist(lapply(pos_list, `[[`, "longitude.deg."))
    all_lat <- unlist(lapply(pos_list, `[[`, "latitude.deg."))
    epsg <- utm_epsg_for(mean(all_lon), mean(all_lat))
    file_zones <- unique(vapply(pos_list, function(x) {
      utm_epsg_for(mean(x$longitude.deg.), mean(x$latitude.deg.))
    }, numeric(1)))
    if (length(file_zones) > 1) {
      warning("Files span several UTM zones; all projected to EPSG:", epsg)
    }
  }


  summary_list <- vector("list", length(pos_list))
  epochs_list <- vector("list", length(pos_list))

  for (i in seq_along(pos_list)) {
    x <- pos_list[[i]]
    f <- files[i]
    header <- attr(x, "pos_header")

    # Project
    xy <- st_coordinates(st_transform(st_as_sf(x,
      coords = c("longitude.deg.", "latitude.deg."), crs = 4326, remove = FALSE), epsg))
    x$x_utm <- xy[, "X"]
    x$y_utm <- xy[, "Y"]

    rel <- reliability(x, reliable_sd_m, reliable_fix_pct)
    s <- summarise_pos(x, epsg, header, f, method, quality, min_run_s,
      window_min, settle_min, rel)
    summary_list[[i]] <- cbind(s, file_id = file_ids[i], file = f)

    x$selected <- FALSE
    x$selected[select_epochs(x, method, quality, min_run_s, window_min, rel)$idx] <- TRUE
    epochs_list[[i]] <- cbind(file_id = file_ids[i], x)

  }

  summary_df <- do.call(rbind, summary_list)
  epochs_df <- do.call(rbind, epochs_list)
  if (!is.null(base_position)) {
    summary_df <- add_base_position(summary_df, pos_list, base_position)
  }
  rownames(summary_df) <- NULL
  rownames(epochs_df) <- NULL

  structure(list(summary = summary_df, epochs = epochs_df), class = "pos2loc")
}


# Printing ------------------------------------------------------------------------

#' @export
print.pos2loc <- function(x, ...) {
  s <- x$summary
  h <- ifelse(is.na(s$rover_elevation_m), s$rover_ellipse_height_m, s$rover_elevation_m)
  # Show the top-level folder as the ID when that is unique
  id <- vapply(strsplit(s$file_id, "/"), `[`, "", 1)
  if (anyDuplicated(id)) id <- s$file_id
  out <- data.frame(
    id = id,
    status = s$rover_solution_status,
    easting = sprintf("%.3f", s$rover_easting_utm_m),
    northing = sprintf("%.3f", s$rover_northing_utm_m),
    height = sprintf("%.3f", h),
    fix_pct = sprintf("%.1f", s$rover_fix_pct),
    reliable = s$rover_reliable,
    settle_m = sprintf("%.3f", s$rover_settling_lateral_m))
  print(out, row.names = FALSE, right = FALSE)
  cat(sprintf("\n%d point(s); %s (EPSG:%s); method: %s\n", nrow(s), s$crs_name[1],
    s$crs_epsg[1], paste(unique(s$position_method), collapse = " | ")))
  cat("Full GEO-TREES table in $summary, epochs in $epochs\n")
  invisible(x)
}




# Fill in base_position_source and reference_frame from the base position
# used, and check it against the base ("ref pos") in each .pos header
add_base_position <- function(summary_df, pos_list, base_position) {
  bp <- base_positions(base_position, nrow(summary_df))
  for (i in seq_len(nrow(summary_df))) {
    h <- attr(pos_list[[i]], "pos_header")
    if (is.na(summary_df$base_position_source[i])) {
      summary_df$base_position_source[i] <- bp$base_position_source[i]
    }
    if (is.na(h$ref_frame) && !is.na(bp$reference_frame[i])) {
      summary_df$reference_frame[i] <- bp$reference_frame[i]
    }
    if (is.na(h$ref_lat)) {
      warning("No base position in the header of ", summary_df$file[i])
      next
    }
    dn <- (h$ref_lat - bp$lat_deg[i]) * pi / 180 * 6371000
    de <- (h$ref_lon - bp$lon_deg[i]) * pi / 180 * 6371000 * cos(bp$lat_deg[i] * pi / 180)
    dh <- h$ref_height - bp$ellipse_height_m[i]
    if (sqrt(dn^2 + de^2) > 0.01 || abs(dh) > 0.01) {
      warning(sprintf(paste0("Base position in %s differs from `base_position` ",
        "by %.3f m horizontally and %.3f m vertically; was it rounded or ",
        "from another session?"), summary_df$file_id[i], sqrt(dn^2 + de^2), dh),
        call. = FALSE)
    }
  }
  summary_df
}


# Base positions (data frame or .sum/.SNX files), one row per .pos/rover file
base_positions <- function(x, n) {
  if (is.character(x)) {
    check_exists(x)
    x <- do.call(rbind, lapply(x, function(f) {
      if (grepl("\\.snx$", f, ignore.case = TRUE)) {
        read_auspos_snx(f)[, c("lat_deg", "lon_deg", "ellipse_height_m",
          "base_position_source", "reference_frame", "coordinate_epoch")]
      } else {
        read_csrs_sum(f)[, c("lat_deg", "lon_deg", "ellipse_height_m",
          "base_position_source", "reference_frame", "coordinate_epoch")]
      }
    }))
  }
  if (!is.data.frame(x) || !all(c("lat_deg", "lon_deg", "ellipse_height_m") %in% names(x))) {
    stop("`base_position` must be a data frame with lat_deg, lon_deg and ",
      "ellipse_height_m (e.g. from read_csrs_sum()), or a .sum/.SNX file.")
  }
  for (v in c("base_position_source", "reference_frame", "coordinate_epoch")) {
    if (!v %in% names(x)) x[[v]] <- NA
  }
  if (nrow(x) == 1) x <- x[rep(1, n), , drop = FALSE]
  if (nrow(x) != n) {
    stop("`base_position` must have one row, or one per rover file (", n, ")")
  }
  if (anyNA(x$lat_deg) || anyNA(x$lon_deg) || anyNA(x$ellipse_height_m)) {
    stop("`base_position` has missing coordinates")
  }
  rownames(x) <- NULL
  x
}

check_exists <- function(f) {
  miss <- f[!file.exists(f)]
  if (length(miss)) stop("Not found: ", paste(miss, collapse = ", "))
  invisible(TRUE)
}
