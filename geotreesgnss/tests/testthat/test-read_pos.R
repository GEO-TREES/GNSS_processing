test_that("read_pos reads epochs and header", {
  f <- system.file("extdata", "example_short.pos",
    package = "geotreesgnss")
  x <- read_pos(f)
  expect_equal(nrow(x), 600)
  expect_true(all(c("latitude.deg.", "longitude.deg.", "height.m.", "Q", "ns")
    %in% names(x)))
  expect_equal(levels(x$Q_fac), q_labels)

  h <- attr(x, "pos_header")
  # Header times are GPST; 18 leap seconds ahead of UTC in 2026
  expect_equal(as.numeric(h$obs_start),
    as.numeric(as.POSIXct("2026-01-04 10:00:00.2", tz = "UTC")), tolerance = 1e-6)
  expect_equal(h$ref_lat, 0.500123456)
  expect_equal(h$height_type, "ellipsoidal")
  expect_equal(h$frame, "WGS84")
  expect_length(h$inp_files, 3)
})

test_that("read_pos rejects files without decimal-degree positions", {
  f <- tempfile(fileext = ".pos")
  writeLines(c("%  GPST   x-ecef(m)   y-ecef(m)   z-ecef(m)   Q  ns",
    "2026/01/01 00:00:00.000 1 2 3 1 5"), f)
  expect_error(read_pos(f), "decimal degrees")
})

test_that("GPS time is converted to UTC with the right leap seconds", {
  t <- as.POSIXct(c("2016-12-31 12:00:00", "2026-01-01 00:00:00"), tz = "UTC")
  expect_equal(as.numeric(t - to_utc(t, "GPST")), c(17, 18))
  expect_equal(to_utc(t, "UTC"), t)
})

test_that("read_rinex_header reads the antenna type", {
  f <- write_rinex_obs(tempfile(fileext = ".26O"))
  h <- read_rinex_header(f)
  expect_equal(h$antenna_type, "EMLRS4          NONE")
  expect_equal(h$antenna_height, 1.65)
})
