# Static base + rover post-processing with RTKLIB's rnx2rtkp

# Height of the L1 phase centre above the antenna reference point (m), as
# applied by Emlid Studio's "<model> offset will be applied". From the
# receivers' specification pages on docs.emlid.com.
antenna_l1_offsets <- c(RS4 = 0.095, RS2 = 0.1349)

# RTKLIB navigation system bit flags
rtk_navsys <- c(GPS = 1, SBAS = 2, GLONASS = 4, Galileo = 8, QZSS = 16,
  BeiDou = 32, NavIC = 64)

#' Post-process rover RINEX against a base station with RTKLIB
#'
#' Computes static base + rover (PPK) solutions with RTKLIB's `rnx2rtkp`,
#' replacing Emlid Studio's static processing. The base position is taken
#' from a CSRS-PPP or AUSPOS solution, so the rover positions are in the same
#' reference frame. The output is an RTKLIB "all solutions" `.pos` file per
#' rover file, ready for [pos2loc()].
#'
#' @section rnx2rtkp:
#' Processing is done by `rnx2rtkp`, the command-line processor of
#' [RTKLIB-EX](https://github.com/rtklibexplorer/RTKLIB) (rtklibexplorer's
#' RTKLIB fork, BSD 2-clause licence; see
#' `system.file("COPYRIGHTS", package = "geotreesgnss")`). Its source is
#' bundled with geotreesgnss and built when the package is installed, so
#' nothing else needs installing. To use another build, e.g. a newer
#' RTKLIB-EX, give its path as `rnx2rtkp` or set
#' `options(geotreesgnss.rnx2rtkp = "/path/to/rnx2rtkp")`.
#'
#' @section Defaults:
#' The defaults reproduce Emlid Studio's static processing settings: static
#' mode, forward filter, L1+L2+L5, 15 degree elevation mask, 35 dBHz SNR mask,
#' GPS, SBAS, GLONASS, Galileo, QZSS and BeiDou, fix-and-hold ambiguity
#' resolution for GPS and GLONASS and BeiDou ambiguity resolution on, with
#' every epoch written (all solutions) as latitude, longitude and ellipsoidal
#' height in decimal degrees, GPS time. Other RTKLIB settings are RTKLIB's
#' defaults; set any RTKLIB option through `options`, e.g.
#' `options = list("pos2-arthres" = 3)`.
#'
#' @section Antenna heights:
#' Antenna heights are measured to the antenna reference point (ARP, the
#' bottom of the receiver). Like Emlid Studio, `rtk_static()` adds the
#' height of the L1 phase centre above the ARP for the named `antenna` model
#' (0.095 m for the Reach RS4/RS4 Pro, 0.1349 m for the Reach RS2/RS2+), for
#' both rover and base. Heights are
#' read from the `ANTENNA: DELTA H/E/N` line of each RINEX header unless
#' given. Alternatively, give an ANTEX calibration file as `antex`: RTKLIB
#' then applies the full frequency-dependent phase-centre offsets and
#' variations for the antenna type in each RINEX header, and `antenna` is
#' ignored.
#'
#' The base position must be that of the ground mark, as CSRS-PPP and AUSPOS
#' report it when the base RINEX header gives the antenna height.
#'
#' @param rover Paths to rover RINEX observation files, one per point.
#' @param base Path(s) to base RINEX observation files: one, or one per
#'   `rover` file.
#' @param base_position Base-station position: a data frame from
#'   [read_csrs_sum()] or [read_auspos_snx()] (one row, or one per `rover`
#'   file), or path(s) to the `.sum` or `.SNX` file(s).
#' @param nav Path(s) to the navigation (ephemeris) RINEX file(s), normally
#'   the one recorded by the field base-station (e.g. `.26P` next to its
#'   `.26O`): under open sky it is more complete than a rover's. All files
#'   given are used for every `rover` file.
#' @param out_dir Folder for the `.pos` files and the RTKLIB configuration
#'   used. `NULL` (default) uses an `rtklib` folder next to each rover file, so
#'   Emlid Studio outputs are not overwritten.
#' @param rover_height,base_height Antenna heights (m) above the mark to the
#'   ARP. `NULL` (default) reads them from the RINEX headers.
#' @param antenna Receiver model whose L1 phase-centre offset is added to the
#'   antenna heights (`"RS4"` or `"RS2"`, which also covers the RS2+), or
#'   the offset itself in metres (e.g. `0` for
#'   none).
#' @param base_antenna As `antenna`, for the base station, if it differs
#'   (e.g. a CORS; see [cors_static()]).
#' @param antex Optional path to an ANTEX (`.atx`) antenna calibration file;
#'   see Antenna heights.
#' @param elev_mask Elevation mask (degrees).
#' @param snr_mask SNR mask (dBHz) applied to all frequencies, rover and base.
#'   `NULL` for none.
#' @param systems Satellite systems used: any of `"GPS"`, `"SBAS"`,
#'   `"GLONASS"`, `"Galileo"`, `"QZSS"`, `"BeiDou"`, `"NavIC"`.
#' @param frequencies Number of frequencies: 1 (L1), 2 (L1+L2) or 3
#'   (L1+L2+L5).
#' @param filter `"forward"`, `"backward"` or `"combined"`.
#' @param ar_mode Integer ambiguity resolution for GPS (and Galileo, QZSS):
#'   `"fix-and-hold"`, `"continuous"`, `"instantaneous"` or `"off"`.
#' @param glo_ar_mode GLONASS ambiguity resolution: `"fix-and-hold"`, `"on"`,
#'   `"autocal"` or `"off"`.
#' @param bds_ar BeiDou ambiguity resolution on (`TRUE`) or off.
#' @param options Named list of further RTKLIB options, which override the
#'   above.
#' @param interval Processing interval (s), e.g. 30 to use every 30th second
#'   of 1 Hz data. `NULL` (default) uses every epoch.
#' @param rnx2rtkp Path to the `rnx2rtkp` program. `NULL` (default) uses
#'   `getOption("geotreesgnss.rnx2rtkp")`, then the `RNX2RTKP` environment
#'   variable, then the copy built with the package, then `rnx2rtkp` on the
#'   `PATH`.
#' @param overwrite Overwrite existing `.pos` files?
#' @param quiet Hide `rnx2rtkp`'s progress messages?
#'
#' @return The paths of the `.pos` files, named by rover file, invisibly. Each
#'   `.pos` file has the RTKLIB configuration used beside it (`.conf`), and two
#'   extra header lines giving the base position source and reference frame,
#'   which [pos2loc()] reports as `base_position_source` and
#'   `reference_frame`.
#'
#' @seealso [pos2loc()], [read_csrs_sum()], [csrs_ppp()]
#'
#' @examples
#' \dontrun{
#' base <- read_csrs_sum("base/Reach_base_raw_20261119.sum")
#' rover <- list.files("rover", "\\.[0-9]{2}O$", recursive = TRUE,
#'   full.names = TRUE)
#' pos <- rtk_static(rover, base = "base/Reach_base_raw_20261119.26O",
#'   base_position = base, nav = "base/Reach_base_raw_20261119.26P")
#' res <- pos2loc(pos)
#'
#' # Compare with Emlid Studio's solutions of the same files
#' plot_compare(pos2loc(emlid_pos_files), res)
#' }
#'
#' @export
rtk_static <- function(rover, base, base_position, nav, out_dir = NULL,
                       rover_height = NULL, base_height = NULL,
                       antenna = "RS4", base_antenna = antenna, antex = NULL,
                       elev_mask = 15, snr_mask = 35,
                       systems = c("GPS", "SBAS", "GLONASS", "Galileo", "QZSS",
                         "BeiDou"),
                       frequencies = 3,
                       filter = c("forward", "backward", "combined"),
                       ar_mode = c("fix-and-hold", "continuous",
                         "instantaneous", "off"),
                       glo_ar_mode = c("fix-and-hold", "on", "autocal", "off"),
                       bds_ar = TRUE, options = list(), interval = NULL,
                       rnx2rtkp = NULL, overwrite = FALSE, quiet = FALSE) {
  filter <- match.arg(filter)
  ar_mode <- match.arg(ar_mode)
  glo_ar_mode <- match.arg(glo_ar_mode)
  systems <- match.arg(systems, names(rtk_navsys), several.ok = TRUE)
  stopifnot(length(rover) >= 1, frequencies %in% 1:3,
    is.list(options), length(options) == 0 || !is.null(names(options)))
  n <- length(rover)
  recycle <- function(x, what) {
    if (length(x) == 1 || length(x) == n) return(rep_len(x, n))
    stop("`", what, "` must have length 1 or the length of `rover` (", n, ")")
  }
  if (missing(nav) || is.null(nav) || !length(nav)) {
    stop("Give `nav`: the navigation file(s), normally the one recorded by ",
      "the field base-station (e.g. the .26P file next to its .26O file)")
  }
  base <- recycle(base, "base")
  check_exists(c(rover, base, nav, antex))
  base_pos <- base_positions(base_position, n)
  if (!is.null(rover_height)) rover_height <- recycle(rover_height, "rover_height")
  if (!is.null(base_height)) base_height <- recycle(base_height, "base_height")

  l1_offset <- function(antenna) {
    if (!is.null(antex)) {
      0
    } else if (is.numeric(antenna)) {
      antenna
    } else if (antenna %in% names(antenna_l1_offsets)) {
      antenna_l1_offsets[[antenna]]
    } else {
      stop("Unknown antenna '", antenna, "'. Use one of ",
        paste0("\"", names(antenna_l1_offsets), "\"", collapse = ", "),
        ", give the L1 phase-centre offset in metres, or give an `antex` file.")
    }
  }
  offset <- l1_offset(antenna)
  base_offset <- l1_offset(base_antenna)
  stopifnot(is.null(interval) || (is.numeric(interval) && interval > 0))

  exe <- find_rnx2rtkp(rnx2rtkp)

  out <- character(n)
  for (i in seq_len(n)) {
    rov_hdr <- read_rinex_header(rover[i])
    base_hdr <- read_rinex_header(base[i])
    h_rov <- if (is.null(rover_height)) rov_hdr$antenna_height else rover_height[i]
    h_base <- if (is.null(base_height)) base_hdr$antenna_height else base_height[i]
    if (is.na(h_rov) || is.na(h_base)) {
      stop("No antenna height in the RINEX header of ",
        if (is.na(h_rov)) rover[i] else base[i],
        "; give `rover_height` / `base_height`.")
    }

    dir <- if (is.null(out_dir)) file.path(dirname(rover[i]), "rtklib") else out_dir
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    stem <- tools::file_path_sans_ext(sub("\\.gz$", "", basename(rover[i])))
    pos_file <- file.path(dir, paste0(stem, ".pos"))
    conf_file <- file.path(dir, paste0(stem, ".conf"))
    if (file.exists(pos_file) && !overwrite) {
      stop(pos_file, " exists; use `overwrite = TRUE` to replace it.")
    }

    conf <- rtk_config(
      base_llh = unlist(base_pos[i, c("lat_deg", "lon_deg", "ellipse_height_m")]),
      rover_delu = h_rov + offset, base_delu = h_base + base_offset,
      rover_ant = if (is.null(antex)) "" else rov_hdr$antenna_type,
      base_ant = if (is.null(antex)) "" else base_hdr$antenna_type,
      antex = antex, elev_mask = elev_mask, snr_mask = snr_mask,
      navsys = sum(rtk_navsys[systems]), frequencies = frequencies,
      filter = filter, ar_mode = ar_mode, glo_ar_mode = glo_ar_mode,
      bds_ar = bds_ar, options = options)
    write_rtk_config(conf, conf_file, c(
      paste("rover:", rover[i]), paste("base:", base[i]),
      sprintf("antenna heights to ARP: rover %.4f m, base %.4f m; L1 offset rover %.4f m, base %.4f m",
        h_rov, h_base, offset, base_offset)))

    if (!quiet) message("Processing ", basename(rover[i]), " (", i, "/", n, ")")
    if (file.exists(pos_file)) file.remove(pos_file)
    run_rnx2rtkp(exe, conf_file, pos_file, c(rover[i], base[i], nav), quiet,
      interval = interval)
    if (!file.exists(pos_file) || !any(!grepl("^%", readLines(pos_file, warn = FALSE)))) {
      warning("rnx2rtkp gave no solutions for ", rover[i])
    } else {
      annotate_pos(pos_file, base_pos[i, ])
    }
    out[i] <- pos_file
  }
  names(out) <- rover
  invisible(out)
}


find_rnx2rtkp <- function(path = NULL) {
  cand <- c(path, getOption("geotreesgnss.rnx2rtkp"), Sys.getenv("RNX2RTKP"),
    bundled_rnx2rtkp(), Sys.which("rnx2rtkp"))
  cand <- cand[!is.na(cand) & nzchar(cand)]
  if (length(cand) && file.exists(cand[1])) return(unname(cand[1]))
  stop("rnx2rtkp not found", if (length(cand)) paste0(" at ", cand[1]), ". ",
    "It is normally built when geotreesgnss is installed; reinstall the ",
    "package, or set options(geotreesgnss.rnx2rtkp = \"/path/to/rnx2rtkp\").")
}

# The copy of rnx2rtkp built when the package was installed
bundled_rnx2rtkp <- function() {
  exe <- if (.Platform$OS.type == "windows") "rnx2rtkp.exe" else "rnx2rtkp"
  system.file("bin", exe, package = "geotreesgnss")
}

# RTKLIB options as a named list of strings
rtk_config <- function(base_llh, rover_delu, base_delu, rover_ant = "",
                       base_ant = "", antex = NULL, elev_mask = 15,
                       snr_mask = 35, navsys = 63, frequencies = 3,
                       filter = "forward", ar_mode = "fix-and-hold",
                       glo_ar_mode = "fix-and-hold", bds_ar = TRUE,
                       options = list()) {
  snr <- if (is.null(snr_mask)) NULL else paste(rep(snr_mask, 9), collapse = ",")
  num <- function(x, d = 4) formatC(x, format = "f", digits = d)
  conf <- list(
    "pos1-posmode" = "static",
    "pos1-frequency" = c("l1", "l1+l2", "l1+l2+l5")[frequencies],
    "pos1-soltype" = filter,
    "pos1-elmask" = num(elev_mask, 1),
    "pos1-snrmask_r" = if (is.null(snr)) "off" else "on",
    "pos1-snrmask_b" = if (is.null(snr)) "off" else "on",
    "pos1-snrmask_L1" = snr,
    "pos1-snrmask_L2" = snr,
    "pos1-snrmask_L5" = snr,
    "pos1-dynamics" = "off",
    "pos1-ionoopt" = "brdc",
    "pos1-tropopt" = "saas",
    "pos1-sateph" = "brdc",
    "pos1-navsys" = as.character(navsys),
    "pos2-armode" = ar_mode,
    "pos2-gloarmode" = glo_ar_mode,
    "pos2-bdsarmode" = if (isTRUE(bds_ar)) "on" else "off",
    "out-solformat" = "llh",
    "out-outhead" = "on",
    "out-outopt" = "on",
    "out-timesys" = "gpst",
    "out-timeform" = "hms",
    "out-timendec" = "3",
    "out-degform" = "deg",
    "out-height" = "ellipsoidal",
    "out-solstatic" = "all",
    "ant1-postype" = "single",
    "ant1-anttype" = rover_ant,
    "ant1-antdele" = "0",
    "ant1-antdeln" = "0",
    "ant1-antdelu" = num(rover_delu),
    "ant2-postype" = "llh",
    "ant2-pos1" = num(base_llh[[1]], 11),
    "ant2-pos2" = num(base_llh[[2]], 11),
    "ant2-pos3" = num(base_llh[[3]], 4),
    "ant2-anttype" = base_ant,
    "ant2-antdele" = "0",
    "ant2-antdeln" = "0",
    "ant2-antdelu" = num(base_delu),
    "file-rcvantfile" = if (is.null(antex)) "" else normalizePath(antex)
  )
  conf <- conf[!vapply(conf, is.null, logical(1))]
  conf[names(options)] <- lapply(options, as.character)
  conf
}

write_rtk_config <- function(conf, file, notes = character(0)) {
  key <- formatC(names(conf), width = -18, flag = "-")
  lines <- c(
    paste("# RTKLIB options written by geotreesgnss::rtk_static(),",
      format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
    if (length(notes)) paste("#", notes),
    paste0(key, "=", unlist(conf)))
  writeLines(lines, file)
  invisible(file)
}

run_rnx2rtkp <- function(exe, conf_file, pos_file, inputs, quiet, interval = NULL) {
  args <- c("-k", shQuote(conf_file), "-o", shQuote(pos_file),
    if (!is.null(interval)) c("-ti", format(interval)), shQuote(inputs))
  res <- suppressWarnings(system2(exe, args, stdout = TRUE, stderr = TRUE))
  status <- attr(res, "status")
  if (!quiet && length(res)) message(paste(res, collapse = "\n"))
  if (!is.null(status) && status != 0) {
    stop("rnx2rtkp failed (exit status ", status, "):\n",
      paste(utils::tail(res, 10), collapse = "\n"))
  }
  invisible(res)
}

# Record where the base position came from, and its frame, in the .pos
# header (just before the column names) for pos2loc()
annotate_pos <- function(pos_file, base_pos) {
  lines <- readLines(pos_file, warn = FALSE)
  hdr <- grep("^%\\s+(GPST|UTC|JST)\\b", lines)
  at <- if (length(hdr)) hdr[length(hdr)] - 1 else 0
  frame <- base_pos$reference_frame
  epoch <- base_pos$coordinate_epoch
  extra <- c(
    if (!is.na(base_pos$base_position_source)) {
      paste("% base src  :", base_pos$base_position_source)
    },
    if (!is.na(frame)) {
      paste0("% ref frame : ", frame,
        if (!is.na(epoch)) paste0(" (base epoch ", epoch, ")"))
    })
  if (length(extra)) writeLines(append(lines, extra, after = at), pos_file)
  invisible(pos_file)
}
