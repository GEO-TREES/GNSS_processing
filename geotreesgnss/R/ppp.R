# Base-station coordinates from online PPP services

#' Base-station coordinates from CSRS-PPP or AUSPOS results
#'
#' Read the coordinates of a station (typically the field base station)
#' processed by an online precise point positioning (PPP) service, and return
#' them in UTM with east, north and up uncertainties.
#'
#' `read_csrs_sum()` reads the `.sum` summary file returned by NRCan CSRS-PPP.
#' The UTM coordinates are CSRS-PPP's own (the `PRJ` line); latitude,
#' longitude, ellipsoidal height and the uncertainties come from the
#' `POS LAT/LON/HGT` lines, at full precision.
#' CSRS-PPP reports 95% uncertainties; these are divided by 1.96 to give
#' standard deviations. The orbit product is read from the names of the SP3
#' orbit files used (`FIN`, `RAP` or `ULT` in the IGS long file name), and the
#' vertical datum, geoid model and orthometric height from the `OHT` line.
#' CSRS-PPP's geoid models only cover Canada, so outside it the orthometric
#' and geoid heights are `NA`.
#'
#' `read_auspos_snx()` reads the SINEX (`.SNX`) file returned by Geoscience
#' Australia's AUSPOS. The ECEF coordinates are converted to the station's UTM
#' zone (or `epsg`), assuming ITRF2020 (EPSG:9988) as used by current AUSPOS
#' solutions. ECEF standard deviations are rotated to east, north and up using
#' the covariance matrix in the file (`SOLUTION/MATRIX_ESTIMATE`); without it,
#' correlations between X, Y and Z are ignored, with a warning.
#'
#' @param file Path to the `.sum` or `.SNX` file.
#' @param station Four-character station code in the SINEX file. `NULL`
#'   (default) uses the first station.
#' @param epsg EPSG code of the projected CRS for the output. `NULL` (default)
#'   uses the station's UTM zone.
#'
#' @return A one-row data frame:
#'   \describe{
#'     \item{`station`}{Station / marker name.}
#'     \item{`lat_deg`, `lon_deg`}{Geodetic latitude and longitude (decimal
#'       degrees, unrounded) in `reference_frame`: the values to enter as the
#'       base position in Emlid Studio or RTKLIB. Print them with at least 9
#'       decimal places (about 0.1 mm); 5 decimal places is about 1 m.}
#'     \item{`easting_utm_m`, `northing_utm_m`}{Projected coordinates (m).}
#'     \item{`ellipse_height_m`}{Ellipsoidal height (m).}
#'     \item{`easting_sd_m`, `northing_sd_m`, `height_sd_m`}{Standard
#'       deviations (m, 1 sigma).}
#'     \item{`crs_name`, `crs_epsg`}{Projected CRS, e.g. `"UTM 27N"`, `32627`.}
#'     \item{`reference_frame`, `coordinate_epoch`}{Frame of the solution and
#'       its epoch as a decimal year.}
#'     \item{`start_time`, `end_time`}{Observation period (UTC), where given.}
#'     \item{`base_position_source`}{`"CSRS-PPP"` or `"AUSPOS"`, with version
#'       where given; suitable for the GEO-TREES `base_position_source`
#'       column.}
#'     \item{`processing_mode`}{`"STATIC"` or `"KINEMATIC"` (CSRS-PPP only).}
#'     \item{`orbit_product`}{Precise orbit product used: `"final"`,
#'       `"rapid"` or `"ultra-rapid"` (CSRS-PPP only). Rapid and ultra-rapid
#'       solutions can be resubmitted once final products are available
#'       (about two weeks after observation).}
#'     \item{`vertical_datum`, `geoid_model`}{Vertical datum and geoid model
#'       CSRS-PPP used for orthometric heights, e.g. `"CGVD2013"`,
#'       `"CGG2013a"`.}
#'     \item{`orthometric_height_m`, `geoid_height_m`}{Orthometric height and
#'       geoid height (m); `NA` outside the geoid model's grid.}
#'     \item{`file`}{The input file.}
#'   }
#'
#' @examples
#' read_csrs_sum(system.file("extdata", "example_base.sum",
#'   package = "geotreesgnss"))
#'
#' @name read_ppp
NULL

#' @rdname read_ppp
#' @export
read_csrs_sum <- function(file) {
  lines <- readLines(file, warn = FALSE)
  field <- function(key) {
    l <- grep(paste0("^", key, "\\s"), lines, value = TRUE)
    if (length(l)) trimws(sub(paste0("^", key), "", l[1])) else NA_character_
  }
  pos <- function(crd) {
    l <- grep(paste0("^POS\\s+", crd, "\\s"), lines, value = TRUE)
    if (length(l) != 1) stop("No single 'POS ", crd, "' line in ", file)
    strsplit(trimws(l), "\\s+")[[1]]
  }

  # POS LAT SYST EPOCH  d m s (a priori)  d m s (estimated)  DIFF  SIGMA(95%) ...
  # POS HGT SYST EPOCH  a priori  estimated  DIFF  SIGMA(95%) ...
  lat_tok <- pos("LAT")
  lon_tok <- pos("LON")
  hgt_tok <- pos("HGT")
  # Estimated latitude/longitude: degrees, minutes, seconds in tokens 8-10.
  # The sign is on the degrees token, which may be "-0"
  dms <- function(tok) {
    d <- tok[8:10]
    v <- abs(as.numeric(d[1])) + as.numeric(d[2]) / 60 + as.numeric(d[3]) / 3600
    if (startsWith(d[1], "-")) -v else v
  }
  sd95 <- c(n = as.numeric(lat_tok[12]), e = as.numeric(lon_tok[12]),
    u = as.numeric(hgt_tok[8]))

  prj <- grep("^PRJ", lines, value = TRUE)
  if (length(prj) < 2) stop("No 'PRJ' projection lines in ", file)
  prj <- utils::read.table(text = prj[1:2], header = TRUE, stringsAsFactors = FALSE)
  if (prj$TYPE != "UTM") stop("Projection in ", file, " is not UTM: ", prj$TYPE)
  csrs_epsg <- ifelse(prj$HEMISPHERE == "N", 32600, 32700) + prj$ZONE

  # CSRS-PPP's own UTM coordinates
  E <- prj$EASTING
  N <- prj$NORTHING
  epsg <- csrs_epsg

  times <- as.POSIXct(c(field("BEG"), field("END")), format = "%Y-%m-%d %H:%M:%OS",
    tz = "UTC")
  ver <- sub("\\s.*", "", field("VER"))

  # OHT  SYST  MODEL  HEIGHT  (the first OHT line is the column header)
  oht <- grep("^OHT\\s", lines, value = TRUE)
  oht <- oht[!grepl("^OHT\\s+SYST\\b", oht)]
  oht <- if (length(oht)) strsplit(trimws(oht[1]), "\\s+")[[1]][-1] else character(0)
  oht <- stats::setNames(as.list(oht[1:3]), c("datum", "model", "height"))

  data.frame(
    station = field("MKR"),
    lat_deg = dms(lat_tok),
    lon_deg = dms(lon_tok),
    easting_utm_m = E,
    northing_utm_m = N,
    ellipse_height_m = as.numeric(hgt_tok[6]),
    easting_sd_m = unname(sd95["e"]) / 1.96,
    northing_sd_m = unname(sd95["n"]) / 1.96,
    height_sd_m = unname(sd95["u"]) / 1.96,
    crs_name = paste("UTM", epsg_label(epsg)),
    crs_epsg = as.integer(epsg),
    reference_frame = lat_tok[3],
    coordinate_epoch = round(sinex_epoch(lat_tok[4]), 4),
    start_time = times[1],
    end_time = times[2],
    base_position_source = trimws(paste("CSRS-PPP", if (is.na(ver)) "" else ver)),
    processing_mode = field("MOD"),
    orbit_product = csrs_orbit_product(lines),
    vertical_datum = oht[["datum"]],
    geoid_model = oht[["model"]],
    orthometric_height_m = suppressWarnings(as.numeric(oht[["height"]])),
    geoid_height_m = suppressWarnings(as.numeric(field("GHT"))),
    file = file,
    stringsAsFactors = FALSE
  )
}

#' @rdname read_ppp
#' @export
read_auspos_snx <- function(file, station = NULL, epsg = NULL) {
  lines <- readLines(file, warn = FALSE)
  block <- function(name) {
    start <- grep(paste0("^\\+", name), lines)
    end <- grep(paste0("^-", name), lines)
    if (length(start) == 0 || length(end) == 0) return(character(0))
    b <- lines[(start[1] + 1):(end[1] - 1)]
    b[!startsWith(b, "*") & nzchar(trimws(b))]
  }

  # SOLUTION/ESTIMATE: INDEX TYPE CODE PT SOLN REF_EPOCH UNIT S VALUE STD_DEV
  est <- block("SOLUTION/ESTIMATE")
  if (length(est) == 0) stop("No SOLUTION/ESTIMATE block in ", file)
  est <- utils::read.table(text = est, stringsAsFactors = FALSE,
    col.names = c("index", "type", "code", "pt", "soln", "ref_epoch", "unit",
      "s", "value", "sd"),
    colClasses = c("integer", rep("character", 7), "numeric", "numeric"))
  stations <- unique(est$code[est$type == "STAX"])
  if (is.null(station)) station <- stations[1]
  if (!station %in% stations) {
    stop("Station '", station, "' not in ", file, ". Stations: ",
      paste(stations, collapse = ", "))
  }
  rows <- match(c("STAX", "STAY", "STAZ"), est$type[est$code == station])
  st <- est[est$code == station, ][rows, ]
  xyz <- st$value

  # Covariance of X, Y, Z
  cov_xyz <- sinex_covariance(lines, st$index)
  if (is.null(cov_xyz)) {
    warning("No covariance matrix in ", file,
      "; X/Y/Z correlations ignored when computing east/north/up uncertainty")
    cov_xyz <- diag(st$sd^2)
  }

  # Geodetic position and rotation of the covariance to east/north/up
  llh <- ecef_to_llh(xyz)
  phi <- llh[1] * pi / 180
  lam <- llh[2] * pi / 180
  R <- rbind(
    c(-sin(lam), cos(lam), 0),
    c(-sin(phi) * cos(lam), -sin(phi) * sin(lam), cos(phi)),
    c(cos(phi) * cos(lam), cos(phi) * sin(lam), sin(phi)))
  sd_enu <- sqrt(diag(R %*% cov_xyz %*% t(R)))

  if (is.null(epsg)) epsg <- utm_epsg_for(llh[2], llh[1])
  utm <- st_coordinates(st_transform(st_sfc(st_point(xyz), crs = 9988), epsg))

  data.frame(
    station = station,
    lat_deg = llh[1],
    lon_deg = llh[2],
    easting_utm_m = unname(utm[1, "X"]),
    northing_utm_m = unname(utm[1, "Y"]),
    ellipse_height_m = llh[3],
    easting_sd_m = sd_enu[1],
    northing_sd_m = sd_enu[2],
    height_sd_m = sd_enu[3],
    crs_name = paste("UTM", epsg_label(epsg)),
    crs_epsg = as.integer(epsg),
    reference_frame = "ITRF2020",
    coordinate_epoch = round(sinex_epoch(st$ref_epoch[1]), 4),
    start_time = as.POSIXct(NA),
    end_time = as.POSIXct(NA),
    base_position_source = "AUSPOS",
    processing_mode = NA_character_,
    orbit_product = NA_character_,
    vertical_datum = NA_character_,
    geoid_model = NA_character_,
    orthometric_height_m = NA_real_,
    geoid_height_m = NA_real_,
    file = file,
    stringsAsFactors = FALSE
  )
}


# Internal helpers -------------------------------------------------------------------

# Orbit product from the SP3 files named in a CSRS-PPP .sum file. IGS long
# names carry the product type in characters 8-10, e.g.
# EMR0MGBFIN_20260830000_01D_05M_ORB.SP3. Several types are joined with "+";
# unrecognised names give "unknown".
csrs_orbit_product <- function(lines) {
  sp3 <- trimws(sub("^SP3", "", grep("^SP3\\s", lines, value = TRUE)))
  if (length(sp3) == 0) return(NA_character_)
  type <- ifelse(grepl("^[A-Z0-9]{3}[0-9][A-Z0-9]{3}[A-Z]{3}_", toupper(basename(sp3))),
    substr(toupper(basename(sp3)), 8, 10), NA_character_)
  lab <- c(FIN = "final", RAP = "rapid", ULT = "ultra-rapid", NRT = "near-real-time")
  out <- unname(lab[type])
  out[is.na(out)] <- "unknown"
  paste(unique(out), collapse = "+")
}

# SINEX epoch "YY:DOY:SSSSS" (or "YYYY:DOY:SSSSS") to decimal year
sinex_epoch <- function(x) {
  p <- as.numeric(strsplit(x, ":")[[1]])
  y <- if (p[1] < 100) ifelse(p[1] < 50, 2000 + p[1], 1900 + p[1]) else p[1]
  t <- as.POSIXct(sprintf("%d-01-01", y), tz = "UTC") + (p[2] - 1) * 86400 + p[3]
  decimal_year(t)
}

# Covariance matrix of the parameters with the given indices, from a SINEX
# SOLUTION/MATRIX_ESTIMATE block (lower or upper triangle; COVA or CORR, where
# a CORR matrix holds standard deviations on its diagonal). NULL if absent.
sinex_covariance <- function(lines, idx) {
  start <- grep("^\\+SOLUTION/MATRIX_ESTIMATE", lines)
  if (length(start) == 0) return(NULL)
  head_line <- lines[start[1]]
  kind <- if (grepl("CORR", head_line)) "CORR" else if (grepl("COVA", head_line)) "COVA" else NA
  if (is.na(kind)) return(NULL)
  end <- grep("^-SOLUTION/MATRIX_ESTIMATE", lines)
  b <- lines[(start[1] + 1):(end[1] - 1)]
  b <- b[!startsWith(b, "*") & nzchar(trimws(b))]
  n <- max(idx)
  m <- matrix(NA_real_, n, n)
  for (l in b) {
    v <- as.numeric(strsplit(trimws(l), "\\s+")[[1]])
    r <- v[1]
    c0 <- v[2]
    vals <- v[-(1:2)]
    for (k in seq_along(vals)) {
      cc <- c0 + k - 1
      if (r <= n && cc <= n) {
        m[r, cc] <- vals[k]
        m[cc, r] <- vals[k]
      }
    }
  }
  m <- m[idx, idx]
  if (anyNA(m)) return(NULL)
  if (kind == "CORR") {
    s <- diag(m)
    m <- m * outer(s, s)
    diag(m) <- s^2
  }
  m
}
