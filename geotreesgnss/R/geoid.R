# Optional: orthometric heights from the EGM2008 global geoid model

#' Orthometric heights from EGM2008
#'
#' Adds orthometric heights (above the EGM2008 geoid, approximately mean sea
#' level) to base-station coordinates from [read_csrs_sum()],
#' [read_auspos_snx()] or [csrs_ppp()]. CSRS-PPP's own geoid models cover
#' Canada only, so elsewhere it reports no orthometric height. The ellipsoidal
#' height is kept unchanged and remains the primary height.
#'
#' The conversion subtracts the EGM2008 geoid height, interpolated by PROJ
#' (through \pkg{sf}) from NGA's grid `us_nga_egm08_25.tif` (2.5 arc-minute,
#' about 80 MB). Either:
#' \itemize{
#'   \item download it once from <https://cdn.proj.org/us_nga_egm08_25.tif>
#'     into a folder and pass that folder as `grid_dir`; or
#'   \item leave `grid_dir = NULL` and set `network = TRUE` to let PROJ fetch
#'     the parts of the grid it needs from the PROJ CDN (cached locally).
#' }
#' The coordinates' reference frame (e.g. ITRF2020) is treated as WGS 84;
#' the difference (centimetres) is negligible for geoid heights, which vary
#' over kilometres. EGM2008's own error is typically 5-20 cm in the tropics,
#' larger than the PPP height uncertainty.
#'
#' @param x Data frame with latitude, longitude and ellipsoidal height columns.
#' @param grid_dir Folder holding `us_nga_egm08_25.tif`, or `NULL`.
#' @param network Allow PROJ to download the grid from the PROJ CDN if it is
#'   not found locally.
#' @param lat,lon,height Names of the latitude, longitude (decimal degrees)
#'   and ellipsoidal height (m) columns.
#'
#' @return `x` with `orthometric_height_m` and `geoid_height_m` (geoid
#'   undulation N, so that orthometric = ellipsoidal - N) filled in, and
#'   `vertical_datum` and `geoid_model` set to `"EGM2008"`.
#'
#' @examples
#' \dontrun{
#' base <- read_csrs_sum("Reach_base_raw_20260101120000.sum")
#' base <- add_egm2008(base, grid_dir = "~/geoid")
#' base[, c("ellipse_height_m", "orthometric_height_m", "geoid_model")]
#' }
#' @export
add_egm2008 <- function(x, grid_dir = NULL, network = FALSE,
    lat = "lat_deg", lon = "lon_deg", height = "ellipse_height_m") {
  miss <- setdiff(c(lat, lon, height), names(x))
  if (length(miss)) stop("Column(s) not in `x`: ", paste(miss, collapse = ", "))
  if (nrow(x) == 0) return(x)

  grid <- "us_nga_egm08_25.tif"
  if (!is.null(grid_dir)) {
    grid <- file.path(normalizePath(path.expand(grid_dir), mustWork = TRUE), grid)
    if (!file.exists(grid)) {
      stop(basename(grid), " not found in ", grid_dir,
        ". Download it from https://cdn.proj.org/us_nga_egm08_25.tif")
    }
  }
  old_net <- sf::sf_proj_network()
  sf::sf_proj_network(isTRUE(network))
  on.exit(sf::sf_proj_network(old_net), add = TRUE)

  h <- x[[height]]
  ok <- !is.na(x[[lat]]) & !is.na(x[[lon]]) & !is.na(h)
  H <- rep(NA_real_, nrow(x))
  if (any(ok)) {
    H[ok] <- egm2008_orthometric(x[[lat]][ok], x[[lon]][ok], h[ok], grid)
  }

  x$orthometric_height_m <- H
  x$geoid_height_m <- h - H
  x$vertical_datum <- ifelse(ok, "EGM2008", NA_character_)
  x$geoid_model <- ifelse(ok, "EGM2008", NA_character_)
  x
}


# Orthometric height H = h - N by an explicit PROJ pipeline with vgridshift.
# An explicit pipeline (not EPSG:4979 -> EPSG:9518) fails when the grid is
# missing instead of falling back to a "ballpark" transformation, and is not
# affected by GDAL caching the transformation chosen before a grid was found.
egm2008_orthometric <- function(lat, lon, h, grid) {
  pipeline <- paste(
    "+proj=pipeline +step +proj=axisswap +order=2,1",
    "+step +proj=unitconvert +xy_in=deg +xy_out=rad",
    paste0("+step +proj=vgridshift +grids=", grid, " +multiplier=-1"),
    "+step +proj=unitconvert +xy_in=rad +xy_out=deg",
    "+step +proj=axisswap +order=2,1")
  pts <- st_sfc(lapply(seq_along(h), function(i) st_point(c(lon[i], lat[i], h[i]))),
    crs = 4979)
  out <- tryCatch(
    suppressWarnings(st_coordinates(st_transform(pts, "EPSG:4979",
      pipeline = pipeline))),
    error = function(e) NULL)
  if (is.null(out) || any(!is.finite(out[, "Z"]))) {
    stop("EGM2008 geoid grid (us_nga_egm08_25.tif) not available to PROJ. ",
      "Download it from https://cdn.proj.org/us_nga_egm08_25.tif and pass ",
      "its folder as `grid_dir`, or use `network = TRUE`.")
  }
  # sf hands the pipeline latitude first and returns its output as is; check
  # this so a change in sf/GDAL can't silently look up the wrong grid cell
  if (!isTRUE(all.equal(unname(out[, "X"]), lat)) ||
      !isTRUE(all.equal(unname(out[, "Y"]), lon))) {
    stop("Unexpected axis order from sf/PROJ; geoid heights not computed")
  }
  unname(out[, "Z"])
}
