test_that("emlid and equivalent options reproduce Emlid Studio's best solution", {
  f <- example_files()
  for (args in list(
    list(method = "emlid"),
    list(method = "last_q", quality = "fix"),
    list(method = "stable", min_run_s = 0),
    list(method = "stable", min_run_s = 0, quality = c("fix", "float", "single")))) {
    res <- do.call(pos2loc, c(list(f), args))
    ok <- vapply(seq_along(f), function(k) matches_best(res, k), logical(1))
    expect_true(all(ok), label = paste(unlist(args), collapse = " "))
  }
})

test_that("output columns follow the GEO-TREES format", {
  res <- pos2loc(example_files())
  cols <- utils::read.csv(system.file("extdata", "pt_cols.csv", package = "geotreesgnss"))
  expect_identical(names(res$summary), c(cols$column_name, "file_id", "file"))
  cls <- vapply(res$summary[cols$column_name], function(v) class(v)[1], "")
  expect_identical(unname(cls), cols$class)
  expect_s3_class(res, "pos2loc")
  # Single-epoch methods select one epoch per file
  one <- pos2loc(example_files(), method = "emlid")
  expect_equal(sum(one$epochs$selected), nrow(one$summary))
})

test_that("single-epoch methods report that epoch's own values", {
  res <- pos2loc(example_files(), method = "emlid")
  for (k in seq_len(nrow(res$summary))) {
    s <- res$summary[k, ]
    ep <- res$epochs[res$epochs$file_id == s$file_id & res$epochs$selected, ]
    expect_equal(s$rover_ellipse_height_m, ep$height.m.)
    expect_equal(s$rover_easting_rms_m, ep$sde.m.)
    expect_equal(s$rover_satellite_n, ep$ns)
    expect_equal(s$rover_sample_used_n, 1L)
  }
})

test_that("stable uses runs of at least min_run_s, or says it fell back", {
  f <- example_files()
  res <- pos2loc(f, method = "stable", min_run_s = 60)
  s <- res$summary
  for (k in seq_len(nrow(s))) {
    x <- res$epochs[res$epochs$file_id == s$file_id[k], ]
    q_sel <- x$Q[x$selected]
    r <- runs_of(x, q_sel)
    ends_long_run <- any(r$end == which(x$selected) & r$dur >= 60)
    expect_true(ends_long_run || grepl("fallback", s$position_method[k]),
      label = s$file_id[k])
  }
  # 240_0 has no fix or float at all
  expect_match(s$position_method[point_of(f) == "240_0"], "fallback")
})

test_that("last_q falls back when the requested quality is absent", {
  f <- example_files()
  s <- pos2loc(f[point_of(f) == "240_0"], method = "last_q", quality = "fix")$summary
  expect_match(s$position_method, "fallback: single")
  expect_equal(s$rover_solution_status, "Single/Autonomous")
})

test_that("mean averages the selected epochs", {
  f <- example_files()[point_of(example_files()) == "0_0"]
  res <- pos2loc(f, method = "mean", quality = "fix", window_min = 5)
  x <- res$epochs
  expect_true(all(x$Q[x$selected] == 1))
  expect_equal(res$summary$rover_ellipse_height_m, mean(x$height.m.[x$selected]))
  expect_equal(res$summary$rover_sample_used_n, sum(x$selected))
  expect_match(res$summary$position_method, "last 5 min")
})

test_that("pos2loc checks its inputs", {
  expect_error(pos2loc(example_dir()), "not folders")
  f <- example_files()[1]
  expect_warning(res <- pos2loc(c(f, "no_such_file.pos")), "Not found")
  expect_equal(nrow(res$summary), 1)
  expect_error(pos2loc(f, method = "median"))
  expect_error(pos2loc(f, reliable_sd_m = 0))
  expect_error(pos2loc(f, quality = "fixed"))
  expect_warning(pos2loc(example_files("best_solution")[1]), "single epoch")
})

test_that("printing gives a compact summary", {
  res <- pos2loc(example_files())
  expect_output(print(res), "point\\(s\\)")
})

test_that("base_position fills the source and frame and checks the header", {
  f <- example_files()[1]
  h <- attr(read_pos(f), "pos_header")
  bp <- data.frame(lat_deg = h$ref_lat, lon_deg = h$ref_lon,
    ellipse_height_m = h$ref_height, base_position_source = "CSRS-PPP 5.15.5",
    reference_frame = "IGS20")
  res <- expect_silent(pos2loc(f, base_position = bp))
  expect_equal(res$summary$base_position_source, "CSRS-PPP 5.15.5")
  expect_equal(res$summary$reference_frame, "IGS20")

  bp$lat_deg <- round(bp$lat_deg, 5)
  bp$lon_deg <- bp$lon_deg + 1e-4
  expect_warning(pos2loc(f, base_position = bp), "differs from `base_position`")
})

test_that("base position can be read from a CSRS-PPP .sum file", {
  f <- system.file("extdata", "example_base.sum",
    package = "geotreesgnss")
  b <- base_positions(f, 2)
  expect_equal(nrow(b), 2)
  expect_equal(b$lat_deg[1], read_csrs_sum(f)$lat_deg)
  expect_match(b$base_position_source[1], "^CSRS-PPP")
})

test_that("reliability is judged from the scatter of the fixed epochs", {
  f <- example_files()
  res <- pos2loc(f)
  s <- res$summary
  for (k in seq_len(nrow(s))) {
    x <- res$epochs[res$epochs$file_id == s$file_id[k], ]
    fx <- x[x$Q == 1, ]
    expect_equal(s$rover_fix_n[k], nrow(fx))
    if (nrow(fx) > 1) {
      expect_equal(s$rover_fix_vertical_sd_m[k], stats::sd(fx$height.m.))
      expect_equal(s$rover_fix_lateral_sd_m[k],
        sqrt(stats::var(fx$x_utm) + stats::var(fx$y_utm)))
    }
    expect_identical(s$rover_reliable[k], s$rover_reliability[k] == "reliable")
  }
  # Only 0_0 has a long, consistent fix
  expect_identical(s$rover_reliable, point_of(f) == "0_0")
  # 240_0 has no fix at all
  expect_false(s$rover_reliable[point_of(f) == "240_0"])
  expect_match(s$rover_reliability[point_of(f) == "240_0"], "no fixed")
  # Loose thresholds make every point with fixes reliable
  loose <- pos2loc(f, reliable_sd_m = 100, reliable_fix_pct = 0)$summary
  expect_identical(loose$rover_reliable, loose$rover_fix_n > 1)
})

test_that("the default method is emlid, and \"auto\" is no longer accepted", {
  f <- example_files()
  expect_identical(pos2loc(f)$summary, pos2loc(f, method = "emlid")$summary)
  expect_true(all(pos2loc(f)$summary$position_method == "emlid"))
  expect_error(pos2loc(f, method = "auto"), "should be one of")
})

test_that("fixed_median uses the median and SD of the fixed epochs", {
  f <- example_files()
  res <- pos2loc(f, method = "fixed_median")
  s <- res$summary
  for (k in which(s$rover_fix_n > 0)) {
    x <- res$epochs[res$epochs$file_id == s$file_id[k], ]
    expect_identical(s$position_method[k], "fixed_median")
    expect_equal(s$rover_ellipse_height_m[k], stats::median(x$height.m.[x$Q == 1]))
    expect_equal(s$rover_elevation_rms_m[k], s$rover_fix_vertical_sd_m[k])
    expect_true(all(x$selected == (x$Q == 1)))
  }
})

test_that("fixed_median falls back without fixes", {
  f <- example_files()
  s <- pos2loc(f[point_of(f) == "240_0"], method = "fixed_median")$summary
  expect_match(s$position_method, "fallback")
})
