# Diagnostic plots of pos2loc() results

# Colours for RTKLIB solution types
q_colours <- c(fix = "#1b9e77", float = "#d95f02", sbas = "#7570b3",
  dgps = "#e7298a", single = "#a6761d", ppp = "#666666")


# Helpers -------------------------------------------------------------------------

# Labels for the points in res$summary
point_labels <- function(res, label = NULL) {
  s <- res$summary
  if (!is.null(label)) return(as.character(s[[label]]))
  if (!is.null(s$point_id) && !anyNA(s$point_id) && !anyDuplicated(s$point_id)) {
    return(as.character(s$point_id))
  }
  id <- vapply(strsplit(s$file_id, "/"), `[`, "", 1)
  if (anyDuplicated(id)) s$file_id else id
}

# Row number of one point in res$summary
point_index <- function(res, i) {
  s <- res$summary
  if (is.character(i)) i <- match(i, s$file_id)
  if (length(i) != 1 || is.na(i) || i < 1 || i > nrow(s)) {
    stop("No such file in res$summary: ", i)
  }
  i
}

# Epochs of one point, with offsets from the reported position and minutes
# since the start of the session
point_epochs <- function(res, i) {
  s <- res$summary[i, ]
  x <- res$epochs[res$epochs$file_id == s$file_id, , drop = FALSE]
  H <- if (is.na(s$rover_elevation_m)) s$rover_ellipse_height_m else s$rover_elevation_m
  x$dE <- x$x_utm - s$rover_easting_utm_m
  x$dN <- x$y_utm - s$rover_northing_utm_m
  x$dH <- x$height.m. - H
  x$minutes <- as.numeric(difftime(x$datetime, min(x$datetime), units = "mins"))
  x
}

# One-line summary of a point's diagnostics, for subtitles
point_subtitle <- function(s) {
  fmt_s <- function(v) if (is.na(v)) "none" else sprintf("%.1f s", v)
  sprintf("%s | %s | fix %.0f%%, float %.0f%%, single %.0f%% | final fix run %s | settling %.3f m H, %.3f m V",
    s$rover_solution_status, s$position_method, s$rover_fix_pct,
    s$rover_float_pct, s$rover_single_pct, fmt_s(s$rover_final_fix_run_s),
    s$rover_settling_lateral_m, s$rover_settling_vertical_m)
}

# Symmetric log-like axis: linear within ~sigma of zero, logarithmic beyond.
# ggplot2 >= 3.5 calls the transformation argument `transform`, older `trans`.
pseudo_log_scale <- function(axis = c("x", "y"), sigma, breaks) {
  axis <- match.arg(axis)
  args <- list(breaks = breaks, labels = format(breaks, drop0trailing = TRUE,
    scientific = FALSE, trim = TRUE))
  arg <- if (utils::packageVersion("ggplot2") >= "3.5.0") "transform" else "trans"
  args[[arg]] <- scales::pseudo_log_trans(sigma = sigma, base = 10)
  do.call(if (axis == "x") scale_x_continuous else scale_y_continuous, args)
}

offset_scale <- function() {
  pseudo_log_scale("y", 0.01, c(-100, -10, -1, -0.1, 0, 0.1, 1, 10, 100))
}


# One point -----------------------------------------------------------------------

#' Diagnostic plots of pos2loc() results
#'
#' Each function takes the result of [pos2loc()] and returns a ggplot, which
#' can be printed or saved with [ggplot2::ggsave()].
#'
#' For one point (`i` is a row number or `file_id` of `res$summary`):
#' \describe{
#'   \item{`plot_convergence()`}{Offset of every epoch from the reported
#'     position over the session, for easting, northing and height, coloured by
#'     solution type. Shows how the solution converged, when fixes were gained
#'     and lost, and which epoch(s) were used.}
#'   \item{`plot_track()`}{Plan view of the same epochs around the reported
#'     position. Shows separate clusters, e.g. a false fix sitting away from
#'     the float solution.}
#' }
#' For all points:
#' \describe{
#'   \item{`plot_quality()`}{Solution type mix (fix / float / single) of each
#'     point, with the horizontal scatter (standard deviation) of its fixed
#'     epochs; reliable points (see [pos2loc()]) are in bold. A dashed line
#'     marks `reliable_fix_pct`.}
#'   \item{`plot_sessions()`}{Timeline of the rover sessions against the base
#'     station logs they were processed with, one panel per base log. Rover
#'     sessions are coloured as reliable, not reliable, or outside the base log
#'     (which cannot be post-processed against it).}
#'   \item{`plot_diagnostics()`}{Final fixed run length, time from the last fix
#'     to the end of the session, and settling, per point. Short fixes and
#'     unsettled solutions stand out.}
#'   \item{`plot_grid_fit()`}{The plot's local grid (`x_rel_m`, `y_rel_m`,
#'     which must be filled in) fitted to the reported positions by rotation
#'     and translation only (a Procrustes fit, as
#'     `BIOMASS::plotPolygonFit(method = "procrustes")`), drawn in grid
#'     coordinates. An arrow runs from each nominal stake to where the GNSS
#'     position places it; its label is the misfit (m). Misfits of a few metres
#'     are invisible on a large plot, so `exaggerate = TRUE` lengthens the
#'     arrows by a stated factor. Points in `exclude` are drawn but not
#'     fitted. The misfits are in `$data$misfit_m` of the returned plot.}
#'   \item{`plot_site()`}{Map of the reported positions and the base station,
#'     coloured by solution status.}
#'   \item{`plot_compare()`}{Horizontal and vertical difference between two
#'     [pos2loc()] results for the same files, e.g. `method = "emlid"` against
#'     `method = "stable"`; or for different solutions of the same points, in
#'     the same order, e.g. Emlid Studio against [rtk_static()].}
#' }
#'
#' Points are labelled with `res$summary$point_id` if it is filled in and
#' unique, otherwise with the first folder of `file_id`.
#'
#' @param res,res_a,res_b Results of [pos2loc()].
#' @param i Row number or `file_id` of the point in `res$summary`.
#' @param label Name of a column of `res$summary` to label points with.
#' @param order Order of the points in `plot_quality()`: `"input"` (as in
#'   `res$summary`, top to bottom) or `"fix"` (by percentage fixed).
#' @param reliable_fix_pct Percentage fixed marked by `plot_quality()`; use
#'   the value given to [pos2loc()].
#' @param base Base station log times for `plot_sessions()`: `NULL` (default)
#'   reads TIME OF FIRST/LAST OBS from the base RINEX file named in each .pos
#'   header, if it can be found; or a character vector of base RINEX
#'   observation files or CSRS-PPP .sum files (matched to `base_id` by file
#'   name); or a data frame with columns `base_id`, `start` and `end`
#'   (POSIXct).
#' @param exaggerate For `plot_grid_fit()`: lengthen the misfit arrows by a
#'   round factor (given in the subtitle) so the largest is about 8% of the
#'   plot's longer side? If `FALSE`, arrows are drawn at true scale.
#' @param exclude For `plot_grid_fit()`: labels of points to draw but leave
#'   out of the fit, e.g. points with no post-processed solution.
#' @param tz Time zone for the time axis of `plot_sessions()`, e.g.
#'   `"Etc/GMT-10"` for UTC+10 (note the reversed sign of `Etc/GMT` names).
#' @param radius Half-width (m) of the area plotted around the reported
#'   position by `plot_track()`. Default: enough to show most epochs of the
#'   last 10 minutes, at least 5 cm. Epochs beyond it are not drawn; the
#'   caption says how many.
#'
#' @return A ggplot object.
#'
#' @examples
#' files <- list.files(system.file("extdata", "example_site", package = "geotreesgnss"),
#'   pattern = "\\.pos$", recursive = TRUE, full.names = TRUE)
#' files <- files[grepl("all_solutions", files)]
#' res <- pos2loc(files)
#'
#' plot_quality(res)
#' plot_quality(res, order = "fix")
#' plot_sessions(res)
#' plot_diagnostics(res)
#' plot_convergence(res, 1)
#' plot_track(res, 1)
#' plot_site(res)
#'
#' # Fill in the grid position of each point before plot_grid_fit()
#' res$summary$point_id <- basename(dirname(dirname(res$summary$file)))
#' res$summary$x_rel_m <- as.numeric(sub("_.*", "", res$summary$point_id))
#' res$summary$y_rel_m <- as.numeric(sub(".*_", "", res$summary$point_id))
#' plot_grid_fit(res, exaggerate = TRUE)
#' plot_compare(res, pos2loc(files, method = "stable"))
#'
#' @name gnss_plots
NULL

#' @rdname gnss_plots
#' @export
plot_convergence <- function(res, i = 1, label = NULL) {
  i <- point_index(res, i)
  s <- res$summary[i, ]
  x <- point_epochs(res, i)

  d <- rbind(
    data.frame(minutes = x$minutes, component = "Easting", offset = x$dE, Q = x$Q_fac),
    data.frame(minutes = x$minutes, component = "Northing", offset = x$dN, Q = x$Q_fac),
    data.frame(minutes = x$minutes, component = "Height", offset = x$dH, Q = x$Q_fac))
  d$component <- factor(d$component, levels = c("Easting", "Northing", "Height"))
  t_sel <- x$minutes[x$selected]

  # Fixed runs, drawn as bars along the bottom of each panel
  fix <- x$Q == 1
  runs <- NULL
  if (any(fix)) {
    id <- cumsum(c(TRUE, diff(fix) != 0))
    r <- split(seq_along(fix), id)
    r <- r[vapply(r, function(k) fix[k[1]], logical(1))]
    runs <- data.frame(
      start = vapply(r, function(k) x$minutes[min(k)], numeric(1)),
      end = vapply(r, function(k) x$minutes[max(k)], numeric(1)))
  }

  p <- ggplot(d, aes(x = minutes, y = offset)) +
    annotate("rect", xmin = min(t_sel), xmax = max(t_sel), ymin = -Inf, ymax = Inf,
      fill = "grey50", alpha = 0.2) +
    geom_vline(xintercept = max(t_sel), colour = "grey30") +
    geom_hline(yintercept = 0, linetype = 2)
  if (!is.null(runs)) {
    p <- p + geom_rect(data = runs, inherit.aes = FALSE,
      aes(xmin = start, xmax = pmax(end, start + 0.1), ymin = -Inf, ymax = -0.06),
      fill = q_colours[["fix"]], alpha = 0.5)
  }
  p +
    geom_point(aes(colour = Q), size = 0.4) +
    facet_wrap(~component, ncol = 1) +
    offset_scale() +
    scale_colour_manual(values = q_colours, drop = TRUE) +
    guides(colour = guide_legend(override.aes = list(size = 2))) +
    labs(
      title = point_labels(res, label)[i],
      subtitle = point_subtitle(s),
      caption = "Grey line: epoch used (band: epochs averaged). Green bars: fixed runs.",
      x = "Minutes since start of session",
      y = "Offset from reported position (m)",
      colour = "Solution type") +
    theme_bw() +
    theme(legend.position = "bottom", plot.subtitle = element_text(size = 8))
}

#' @rdname gnss_plots
#' @export
plot_track <- function(res, i = 1, radius = NULL, label = NULL) {
  i <- point_index(res, i)
  s <- res$summary[i, ]
  x <- point_epochs(res, i)
  dist <- sqrt(x$dE^2 + x$dN^2)
  if (is.null(radius)) {
    recent <- x$minutes >= max(x$minutes) - 10
    radius <- max(0.05, stats::quantile(dist[recent], 0.95))
  }
  n_out <- sum(abs(x$dE) > radius | abs(x$dN) > radius)
  rms <- s$rover_lateral_rms_m
  circle <- function(r) {
    a <- seq(0, 2 * pi, length.out = 100)
    data.frame(dE = r * cos(a), dN = r * sin(a))
  }

  ggplot(x, aes(x = dE, y = dN)) +
    geom_hline(yintercept = 0, linetype = 2, colour = "grey60") +
    geom_vline(xintercept = 0, linetype = 2, colour = "grey60") +
    geom_path(colour = "grey80", linewidth = 0.2) +
    geom_point(aes(colour = Q_fac), size = 0.8) +
    geom_path(data = circle(rms), colour = "black") +
    annotate("point", x = 0, y = 0, shape = 3, size = 5, stroke = 1) +
    scale_colour_manual(values = q_colours, drop = TRUE) +
    coord_equal(xlim = c(-radius, radius), ylim = c(-radius, radius)) +
    guides(colour = guide_legend(override.aes = list(size = 2))) +
    labs(
      title = point_labels(res, label)[i],
      subtitle = point_subtitle(s),
      caption = sprintf(paste0("Cross: reported position. Circle: reported lateral RMS. ",
        "Grey line joins epochs in time.\n%d of %d epochs lie beyond the plotted area ",
        "(radius = %.2f m)."), n_out, nrow(x), radius),
      x = "Easting offset (m)", y = "Northing offset (m)",
      colour = "Solution type") +
    theme_bw() +
    theme(legend.position = "bottom", plot.subtitle = element_text(size = 8))
}


# All points ------------------------------------------------------------------------

#' @rdname gnss_plots
#' @export
plot_quality <- function(res, label = NULL, order = c("input", "fix"),
                         reliable_fix_pct = 25) {
  order <- match.arg(order)
  s <- res$summary
  lab <- point_labels(res, label)
  lev <- if (order == "fix") lab[order(s$rover_fix_pct, s$rover_float_pct)] else rev(lab)
  lab <- factor(lab, levels = unique(lev))
  d <- rbind(
    data.frame(point = lab, type = "fix", pct = s$rover_fix_pct),
    data.frame(point = lab, type = "float", pct = s$rover_float_pct),
    data.frame(point = lab, type = "single", pct = s$rover_single_pct),
    data.frame(point = lab, type = "other",
      pct = pmax(0, 100 - s$rover_fix_pct - s$rover_float_pct - s$rover_single_pct)))
  d$type <- factor(d$type, levels = rev(c("fix", "float", "single", "other")))
  d <- d[d$pct > 0, ]

  # Measured precision of the fixed epochs, bold where the point is reliable
  sd_txt <- ifelse(is.na(s$rover_fix_lateral_sd_m), "no fix",
    sprintf("%.2f m", s$rover_fix_lateral_sd_m))
  txt <- data.frame(point = lab, label = sd_txt,
    face = ifelse(s$rover_reliable %in% TRUE, "bold", "plain"))

  ggplot(d, aes(x = pct, y = point, fill = type)) +
    geom_col(width = 0.75, colour = "white", linewidth = 0.3) +
    geom_vline(xintercept = reliable_fix_pct, linetype = 2, colour = "grey30") +
    geom_text(data = txt, inherit.aes = FALSE,
      aes(x = 103, y = point, label = label, fontface = face), hjust = 0, size = 3) +
    scale_fill_manual(values = c(q_colours[c("fix", "float", "single")], other = "grey70"),
      breaks = c("fix", "float", "single", "other")) +
    scale_x_continuous(limits = c(0, 122), breaks = seq(0, 100, 25),
      expand = expansion(mult = c(0, 0))) +
    coord_cartesian(clip = "off") +
    labs(x = "Epochs (%)", y = NULL, fill = "Solution type",
      title = "Solution type of all epochs, by point",
      subtitle = sprintf(paste0("Dashed line: %g%% fixed.\nRight: horizontal scatter (SD) ",
        "of the fixed epochs; bold = reliable point."), reliable_fix_pct)) +
    theme_bw() +
    theme(legend.position = "bottom", panel.grid.major.y = element_blank())
}

#' @rdname gnss_plots
#' @export
plot_diagnostics <- function(res, label = NULL) {
  s <- res$summary
  lab <- point_labels(res, label)
  lab <- factor(lab, levels = lab[order(s$rover_fix_pct)])
  metrics <- c(
    rover_final_fix_run_s = "Final fixed run (s)",
    rover_last_fix_to_end_s = "Last fix to end of session (s)",
    rover_settling_lateral_m = "Settling, horizontal (m)",
    rover_settling_vertical_m = "Settling, vertical (m)")
  d <- do.call(rbind, lapply(names(metrics), function(m) {
    data.frame(point = lab, metric = metrics[[m]], value = s[[m]],
      status = s$rover_solution_status)
  }))
  d$metric <- factor(d$metric, levels = metrics)
  d$missing <- is.na(d$value)

  ggplot(d[!d$missing, ], aes(x = value, y = point)) +
    geom_segment(aes(x = 0, xend = value, yend = point), colour = "grey75") +
    geom_point(aes(colour = status), size = 2.5) +
    geom_text(data = d[d$missing, ], aes(x = 0, y = point), label = "no fix",
      hjust = 0, size = 2.5, colour = "grey40") +
    facet_wrap(~metric, nrow = 1, scales = "free_x") +
    pseudo_log_scale("x", 0.001, c(0, 0.01, 0.1, 1, 10, 100, 1000)) +
    labs(x = NULL, y = NULL, colour = "Solution status",
      title = "Fix timing and settling, by point",
      subtitle = paste("Look for: short final fixed runs, a long time since the last fix,",
        "and large settling (the solution was still moving)")) +
    theme_bw() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
      axis.text.x = element_text(size = 7))
}

#' @rdname gnss_plots
#' @export
plot_site <- function(res, label = NULL) {
  s <- res$summary
  s$label <- point_labels(res, label)
  base <- unique(s[!is.na(s$base_easting_utm_m),
    c("base_id", "base_easting_utm_m", "base_northing_utm_m")])

  p <- ggplot(s, aes(x = rover_easting_utm_m, y = rover_northing_utm_m))
  if (nrow(base)) {
    p <- p +
      geom_segment(aes(xend = base_easting_utm_m, yend = base_northing_utm_m),
        colour = "grey85") +
      geom_point(data = base, aes(x = base_easting_utm_m, y = base_northing_utm_m),
        shape = 17, size = 3) +
      geom_text(data = base, aes(x = base_easting_utm_m, y = base_northing_utm_m,
        label = "Base"), vjust = -1, size = 3)
  }
  p +
    geom_point(aes(colour = rover_solution_status), size = 2.5) +
    geom_text(aes(label = label), vjust = -1, size = 3) +
    scale_x_continuous(expand = expansion(mult = 0.1)) +
    scale_y_continuous(expand = expansion(mult = 0.1)) +
    coord_equal() +
    labs(x = sprintf("Easting (m, %s)", s$crs_name[1]),
      y = sprintf("Northing (m, %s)", s$crs_name[1]),
      colour = "Solution status", title = "Reported positions",
      subtitle = "Grey lines: baselines to the base station") +
    theme_bw() +
    theme(legend.position = "bottom")
}

#' @rdname gnss_plots
#' @export
plot_compare <- function(res_a, res_b, label = NULL) {
  a <- res_a$summary
  same_files <- all(a$file %in% res_b$summary$file)
  if (same_files) {
    b <- res_b$summary[match(a$file, res_b$summary$file), ]
  } else if (nrow(a) == nrow(res_b$summary)) {
    # Different solutions of the same points, e.g. Emlid Studio vs
    # rtk_static(): pair them in order
    b <- res_b$summary
    message("res_a and res_b are from different files; pairing them in order")
  } else {
    stop("res_a and res_b must be from the same files, or have the same ",
      "number of points (paired in order)")
  }
  h <- function(s) ifelse(is.na(s$rover_elevation_m), s$rover_ellipse_height_m, s$rover_elevation_m)
  lab <- point_labels(res_a, label)
  name <- function(s) {
    v <- if (same_files) sub(" \\(.*", "", s$position_method) else s$processing_software
    paste(unique(v), collapse = "/")
  }
  d <- rbind(
    data.frame(point = lab, component = "Horizontal",
      diff = sqrt((b$rover_easting_utm_m - a$rover_easting_utm_m)^2 +
        (b$rover_northing_utm_m - a$rover_northing_utm_m)^2)),
    data.frame(point = lab, component = "Vertical", diff = abs(h(b) - h(a))))
  d$point <- factor(d$point, levels = lab[order(d$diff[d$component == "Horizontal"])])

  ggplot(d, aes(x = diff, y = point)) +
    geom_segment(aes(x = 0, xend = diff, yend = point), colour = "grey75") +
    geom_point(size = 2.5) +
    facet_wrap(~component, nrow = 1, scales = "free_x") +
    pseudo_log_scale("x", 0.001, c(0, 0.001, 0.01, 0.1, 1, 10)) +
    labs(x = "Distance between positions (m)", y = NULL,
      title = sprintf("Difference between methods: %s vs %s", name(a), name(b))) +
    theme_bw() +
    theme(panel.grid.minor = element_blank())
}

#' @rdname gnss_plots
#' @export
plot_sessions <- function(res, base = NULL, tz = "UTC", label = NULL) {
  s <- res$summary
  rv <- data.frame(
    point = point_labels(res, label),
    base_id = ifelse(is.na(s$base_id), "No base", s$base_id),
    start = as.POSIXct(s$rover_start_time, tz = "UTC"),
    end = as.POSIXct(s$rover_end_time, tz = "UTC"),
    reliable = s$rover_reliable %in% TRUE)

  bl <- base_logs(base, s)
  bl <- bl[bl$base_id %in% rv$base_id & !is.na(bl$start) & !is.na(bl$end), , drop = FALSE]
  i <- match(rv$base_id, bl$base_id)
  inside <- !is.na(i) & rv$start >= bl$start[i] & rv$end <= bl$end[i]
  outside <- !is.na(i) & (rv$start >= bl$end[i] | rv$end <= bl$start[i])
  rv$status <- ifelse(outside, "Outside base log",
    ifelse(!is.na(i) & !inside, "Partly outside base log",
      ifelse(rv$reliable, "Reliable", "Not reliable")))
  rv$status <- factor(rv$status, levels = c("Reliable", "Not reliable",
    "Partly outside base log", "Outside base log"))

  # One row per rover session within each base log, in time order
  rv <- rv[order(rv$base_id, rv$start), ]
  rv$row <- stats::ave(as.numeric(rv$start), rv$base_id, FUN = seq_along)
  rv$panel <- rv$base_id
  bl$panel <- bl$base_id
  local <- function(t) as.POSIXct(format(t, tz = tz, usetz = FALSE), tz = "UTC")

  cols <- c("Reliable" = q_colours[["fix"]], "Not reliable" = q_colours[["float"]],
    "Partly outside base log" = q_colours[["single"]], "Outside base log" = "grey50")
  p <- ggplot()
  if (nrow(bl)) {
    p <- p +
      geom_rect(data = bl, aes(xmin = local(start), xmax = local(end), ymin = 0.15,
        ymax = 0.85), fill = "grey20") +
      geom_text(data = bl, aes(x = local(start), y = 0.5), label = "Base log",
        colour = "white", hjust = -0.1, size = 3)
  }
  missing <- setdiff(unique(rv$base_id), bl$base_id)
  p +
    geom_rect(data = rv, aes(xmin = local(start), xmax = local(end), ymin = row + 0.25,
      ymax = row + 0.75, fill = status)) +
    geom_text(data = rv, aes(x = local(end), y = row + 0.5, label = point),
      hjust = -0.1, size = 3) +
    facet_wrap(~panel, ncol = 1, scales = "free") +
    scale_fill_manual(values = cols, drop = TRUE) +
    scale_x_datetime(expand = expansion(mult = c(0.02, 0.1))) +
    scale_y_continuous(breaks = NULL) +
    labs(x = sprintf("Time (%s)", tz), y = NULL, fill = NULL,
      title = "Rover sessions against the base station logs",
      subtitle = "A rover session outside its base log cannot be post-processed against it",
      caption = if (length(missing)) paste("Base log times unknown for:",
        paste(missing, collapse = ", ")) else NULL) +
    theme_bw() +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
      strip.text = element_text(hjust = 0))
}

# Base station log start and end times, one row per base_id
base_logs <- function(base, s) {
  empty <- data.frame(base_id = character(0), start = as.POSIXct(character(0), tz = "UTC"),
    end = as.POSIXct(character(0), tz = "UTC"))
  if (is.data.frame(base)) {
    if (!all(c("base_id", "start", "end") %in% names(base))) {
      stop("`base` data frame needs columns base_id, start and end")
    }
    return(data.frame(base_id = as.character(base$base_id),
      start = as.POSIXct(base$start, tz = "UTC"), end = as.POSIXct(base$end, tz = "UTC")))
  }
  stem <- function(f) tools::file_path_sans_ext(sub("(\\.gz)?$", "", basename(f)))
  if (is.character(base)) {
    out <- lapply(base, function(f) {
      if (grepl("\\.sum$", f, ignore.case = TRUE)) {
        x <- read_csrs_sum(f)
        data.frame(base_id = stem(f), start = x$start_time, end = x$end_time)
      } else {
        h <- read_rinex_header(f)
        data.frame(base_id = stem(f), start = h$first_obs, end = h$last_obs)
      }
    })
    return(do.call(rbind, c(list(empty), out)))
  }
  if (!is.null(base)) stop("`base` must be NULL, file paths or a data frame")
  # Base RINEX named in each .pos header
  out <- lapply(unique(s$file), function(f) {
    lines <- readLines(f, n = 100, warn = FALSE)
    hdr <- parse_pos_header(lines[startsWith(lines, "%")], "GPST")
    obs <- hdr$inp_files[is_obs_file(hdr$inp_files)]
    if (length(obs) < 2) return(NULL)
    h <- read_rinex_header(find_input(obs[2], f))
    data.frame(base_id = stem(obs[2]), start = h$first_obs, end = h$last_obs)
  })
  out <- do.call(rbind, c(list(empty), out))
  out[!duplicated(out$base_id), , drop = FALSE]
}

#' @rdname gnss_plots
#' @export
plot_grid_fit <- function(res, exaggerate = FALSE, exclude = NULL, label = NULL) {
  stopifnot(is.logical(exaggerate), length(exaggerate) == 1, !is.na(exaggerate))
  s <- res$summary
  d <- data.frame(point = point_labels(res, label), x = s$x_rel_m, y = s$y_rel_m,
    E = s$rover_easting_utm_m, N = s$rover_northing_utm_m,
    reliable = s$rover_reliable %in% TRUE)
  d <- d[stats::complete.cases(d[, c("x", "y", "E", "N")]), , drop = FALSE]
  d$fitted <- !d$point %in% exclude
  if (sum(d$fitted) < 3) {
    stop("plot_grid_fit() needs at least 3 points with x_rel_m and y_rel_m filled ",
      "in res$summary (and not in `exclude`)")
  }

  # Procrustes fit (rotation and translation, no scaling) of the grid to the
  # GNSS positions, as BIOMASS:::procrust()
  f <- d[d$fitted, ]
  X <- cbind(f$E, f$N)
  Y <- cbind(f$x, f$y)
  xm <- colMeans(X)
  ym <- colMeans(Y)
  sv <- svd(crossprod(sweep(X, 2, xm), sweep(Y, 2, ym)))
  A <- sv$v %*% t(sv$u)
  b <- xm - ym %*% A
  # GNSS positions in grid coordinates (A is orthogonal: its inverse is t(A))
  g <- sweep(cbind(d$E, d$N), 2, b) %*% t(A)
  d$dx <- g[, 1] - d$x
  d$dy <- g[, 2] - d$y
  d$misfit_m <- sqrt(d$dx^2 + d$dy^2)

  span <- max(diff(range(d$x)), diff(range(d$y)))
  k <- 1
  if (exaggerate && max(d$misfit_m) > 0) {
    raw <- 0.08 * span / max(d$misfit_m)
    nice <- c(1, 2, 5, 10)
    k <- max(1, nice[findInterval(raw / 10^floor(log10(raw)), nice)] * 10^floor(log10(raw)))
  }
  d$xend <- d$x + k * d$dx
  d$yend <- d$y + k * d$dy
  d$status <- factor(ifelse(!d$fitted, "Not fitted", ifelse(d$reliable, "Reliable",
    "Not reliable")), levels = c("Reliable", "Not reliable", "Not fitted"))
  rms <- sqrt(mean(d$misfit_m[d$fitted]^2))

  # Grid lines through the nominal positions
  xs <- sort(unique(d$x))
  ys <- sort(unique(d$y))
  grid <- rbind(
    data.frame(x = xs, xend = xs, y = min(ys), yend = max(ys)),
    data.frame(x = min(xs), xend = max(xs), y = ys, yend = ys))
  cols <- c("Reliable" = q_colours[["fix"]], "Not reliable" = q_colours[["float"]],
    "Not fitted" = "grey50")

  ggplot(d) +
    geom_segment(data = grid, aes(x = x, y = y, xend = xend, yend = yend),
      colour = "grey80") +
    geom_segment(aes(x = x, y = y, xend = xend, yend = yend, colour = status),
      linewidth = 0.8, arrow = arrow(length = unit(2, "mm"), type = "closed")) +
    geom_point(aes(x = x, y = y), shape = 21, fill = "white", size = 2) +
    geom_text(aes(x = xend, y = yend, label = sprintf("%s\n%.1f m", point, misfit_m),
      vjust = ifelse(dy >= 0, -0.3, 1.3)), size = 2.8, lineheight = 0.9) +
    scale_colour_manual(values = cols, drop = TRUE) +
    scale_x_continuous(expand = expansion(mult = 0.12)) +
    scale_y_continuous(expand = expansion(mult = 0.15)) +
    coord_equal() +
    labs(x = "Grid x (m)", y = "Grid y (m)", colour = NULL,
      title = "Misfit between the GNSS positions and the plot grid",
      subtitle = sprintf(paste0("Rotation and translation fitted to %d points; misfit RMS %.2f m, ",
        "max %.2f m.\nArrows: nominal stake to GNSS position, %s."), sum(d$fitted), rms,
        max(d$misfit_m[d$fitted]), if (k > 1) sprintf("lengthened %gx", k) else "true scale")) +
    theme_bw() +
    theme(legend.position = "bottom", panel.grid = element_blank())
}
