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
