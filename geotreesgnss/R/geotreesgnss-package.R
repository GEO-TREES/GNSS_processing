#' geotreesgnss: GNSS processing for GEO-TREES plot geo-location
#'
#' Derives plot survey point positions from Emlid Studio (or RTKLIB) static
#' GNSS solutions in the GEO-TREES GNSS point format, with diagnostic plots,
#' and reads base-station coordinates from CSRS-PPP and AUSPOS results.
#'
#' Main functions:
#' \itemize{
#'   \item [pos2loc()]: one position per `.pos` file, in the GEO-TREES format.
#'   \item [plot_convergence()], [plot_track()], [plot_quality()],
#'     [plot_diagnostics()], [plot_site()], [plot_compare()]: diagnostic plots.
#'   \item [read_csrs_sum()], [read_auspos_snx()]: base-station coordinates
#'     from online PPP services.
#'   \item [rtk_static()]: static base + rover post-processing with RTKLIB's
#'     `rnx2rtkp`, replacing Emlid Studio's static processing.
#'   \item [csrs_ppp()]: submit base-station RINEX to CSRS-PPP and read the
#'     results.
#'   \item [add_egm2008()]: optional orthometric heights from EGM2008.
#' }
#'
#' @importFrom sf st_as_sf st_coordinates st_point st_sfc st_transform
#' @importFrom utils read.table tail
#' @import ggplot2
#' @keywords internal
"_PACKAGE"

# Column names used inside ggplot2::aes()
utils::globalVariables(c("Q", "Q_fac", "base_easting_utm_m",
  "base_northing_utm_m", "dE", "dN", "end", "minutes", "offset", "pct",
  "point", "rover_easting_utm_m", "rover_northing_utm_m",
  "rover_solution_status", "start", "status", "type", "value"))
