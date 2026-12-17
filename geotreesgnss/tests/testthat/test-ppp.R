test_that("read_csrs_sum reads CSRS-PPP coordinates and uncertainties", {
  f <- system.file("extdata", "example_base.sum", package = "geotreesgnss")
  b <- read_csrs_sum(f)
  expect_equal(nrow(b), 1)
  expect_equal(b$station, "BASE")
  expect_equal(b$easting_utm_m, 611203.621)
  expect_equal(b$northing_utm_m, 55287.148)
  # 0 30 0.44444, -20 0 2.35556 at full precision
  expect_equal(b$lat_deg, 30 / 60 + 0.44444 / 3600)
  expect_equal(b$lon_deg, -(20 + 2.35556 / 3600))
  expect_equal(b$ellipse_height_m, 52.3456)
  expect_equal(b$easting_sd_m, 0.0036 / 1.96)
  expect_equal(b$northing_sd_m, 0.0029 / 1.96)
  expect_equal(b$height_sd_m, 0.0142 / 1.96)
  expect_equal(b$crs_epsg, 32627L)
  expect_equal(b$crs_name, "UTM 27N")
  expect_equal(b$reference_frame, "IGc20")
  expect_equal(b$base_position_source, "CSRS-PPP 5.14.0")

  # The UTM coordinates agree with CSRS-PPP's ECEF coordinates
  xyz <- c(5993285.7503, -2181455.1296, 55300.5577)
  utm <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(xyz),
    crs = 9988), 32627))
  expect_lt(abs(utm[1, "X"] - b$easting_utm_m), 0.01)
  expect_lt(abs(utm[1, "Y"] - b$northing_utm_m), 0.01)
})

test_that("read_auspos_snx reads SINEX coordinates and rotates uncertainties", {
  csrs <- read_csrs_sum(system.file("extdata", "example_base.sum",
    package = "geotreesgnss"))
  s <- write_snx("COVA")
  a <- read_auspos_snx(s$file)
  expect_equal(a$station, "BASE")
  expect_equal(a$crs_epsg, 32627L)
  expect_lt(abs(a$easting_utm_m - csrs$easting_utm_m), 0.01)
  expect_lt(abs(a$northing_utm_m - csrs$northing_utm_m), 0.01)
  expect_lt(abs(a$lat_deg - csrs$lat_deg) * 111320, 0.01)
  expect_lt(abs(a$lon_deg - csrs$lon_deg) * 111320, 0.01)
  expect_lt(abs(a$ellipse_height_m - csrs$ellipse_height_m), 0.01)
  expect_equal(a$coordinate_epoch, round(2026 + (83.5 * 86400) / (365 * 86400), 4))

  # East/north/up variances sum to the X/Y/Z variances (rotation is orthonormal)
  expect_equal(a$easting_sd_m^2 + a$northing_sd_m^2 + a$height_sd_m^2,
    sum(diag(s$cov)))
  # A correlation matrix gives the same answer as the covariance matrix
  b <- read_auspos_snx(write_snx("CORR")$file)
  expect_equal(b$easting_sd_m, a$easting_sd_m)
  expect_equal(b$height_sd_m, a$height_sd_m)
  # Without a matrix, correlations are ignored, with a warning
  expect_warning(read_auspos_snx(write_snx("none")$file), "correlations ignored")
  expect_error(read_auspos_snx(s$file, station = "XXXX"), "not in")
})

test_that("read_csrs_sum reads latitude/longitude signs, including -0 degrees", {
  f <- system.file("extdata", "example_base.sum", package = "geotreesgnss")
  b <- read_csrs_sum(f)
  # Latitude/longitude agree with CSRS-PPP's ECEF coordinates to < 1 mm
  llh <- ecef_to_llh(c(5993285.7503, -2181455.1296, 55300.5577))
  expect_lt(abs(llh[1] - b$lat_deg) * 111320, 0.001)
  expect_lt(abs(llh[2] - b$lon_deg) * 111320 * cos(llh[1] * pi / 180), 0.001)

  lines <- readLines(f)
  i <- grep("^POS LAT", lines)
  lines[i] <- sub("0 30  0.44444", "-0 13 39.71527", lines[i], fixed = TRUE)
  g <- tempfile(fileext = ".sum")
  writeLines(lines, g)
  expect_equal(read_csrs_sum(g)$lat_deg, -(13 / 60 + 39.71527 / 3600))
})
