test_that("plot functions return buildable ggplots", {
  f <- example_files()
  res <- pos2loc(f)
  res$summary$point_id <- point_of(f)
  plots <- list(
    plot_convergence(res, 1),
    plot_convergence(res, res$summary$file_id[2]),
    plot_track(res, 1),
    plot_track(res, 3, radius = 0.1),
    plot_quality(res),
    plot_diagnostics(res),
    plot_site(res),
    plot_compare(res, pos2loc(f, method = "stable")))
  for (p in plots) {
    expect_s3_class(p, "ggplot")
    expect_no_error(ggplot2::ggplot_build(p))
  }
  expect_error(plot_track(res, 99), "No such file")
})

test_that("plot_compare pairs different files in order", {
  a <- pos2loc(example_files()[1:2])
  b <- pos2loc(example_files()[2:3])
  expect_message(p <- plot_compare(a, b), "pairing them in order")
  expect_s3_class(p, "ggplot")
  expect_error(plot_compare(a, pos2loc(example_files()[1])), "same number")
})

test_that("plot_quality orders points and marks reliable ones", {
  f <- example_files()
  res <- pos2loc(f)
  res$summary$point_id <- point_of(f)
  p <- plot_quality(res)
  expect_equal(levels(p$data$point), rev(point_of(f)))
  p2 <- plot_quality(res, order = "fix", reliable_fix_pct = 50)
  expect_no_error(ggplot2::ggplot_build(p2))
  txt <- p$layers[[3]]$data
  expect_equal(txt$face[txt$point == "0_0"], "bold")
  expect_equal(txt$label[txt$point == "240_0"], "no fix")
})

test_that("plot_sessions flags rover sessions outside the base log", {
  f <- example_files()
  res <- pos2loc(f)
  res$summary$point_id <- point_of(f)
  # No base RINEX in the example data: rover sessions only, with a caption
  p0 <- plot_sessions(res)
  expect_no_error(ggplot2::ggplot_build(p0))
  expect_match(p0$labels$caption, "Base log times unknown")

  s <- res$summary
  st <- as.POSIXct(s$rover_start_time, tz = "UTC")
  en <- as.POSIXct(s$rover_end_time, tz = "UTC")
  ids <- unique(s$base_id)
  # Base log ends before the last session of each base starts
  cut <- tapply(st, s$base_id, max)
  base <- data.frame(base_id = ids,
    start = as.POSIXct(tapply(st, s$base_id, min)[ids], tz = "UTC") - 3600,
    end = as.POSIXct(cut[ids], tz = "UTC") - 60)
  p <- plot_sessions(res, base = base, tz = "Etc/GMT-10")
  expect_no_error(ggplot2::ggplot_build(p))
  d <- p$layers[[3]]$data
  last <- d$start == ave(as.numeric(d$start), d$base_id, FUN = max)
  expect_true(all(d$status[last] == "Outside base log"))
  expect_false(any(d$status[!last] %in% c("Outside base log", "Partly outside base log")))
  expect_null(p$labels$caption)
  expect_error(plot_sessions(res, base = data.frame(x = 1)), "base_id, start and end")
})

test_that("plot_sessions reads base times from CSRS-PPP .sum files", {
  sum_file <- system.file("extdata", "example_base.sum", package = "geotreesgnss")
  b <- base_logs(sum_file, NULL)
  expect_equal(nrow(b), 1)
  expect_equal(b$base_id, "example_base")
  expect_s3_class(b$start, "POSIXct")
  expect_true(b$end > b$start)
})
