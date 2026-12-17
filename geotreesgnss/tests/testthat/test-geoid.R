# A fake EGM2008 grid with a known geoid height N = lon + 200 + 1000 * lat
# (at cell centres), so the lookup and its sign can be checked
fake_egm2008 <- function() {
  dir <- tempfile()
  dir.create(dir)
  asc <- file.path(dir, "grid.asc")
  rows <- vapply(seq(89.5, -89.5, -1), function(lat) {
    paste(seq(-179.5, 179.5, 1) + 200 + 1000 * lat, collapse = " ")
  }, "")
  writeLines(c("ncols 360", "nrows 180", "xllcorner -180", "yllcorner -90",
    "cellsize 1", rows), asc)
  sf::gdal_utils("translate", asc, file.path(dir, "us_nga_egm08_25.tif"),
    options = c("-a_srs", "EPSG:4326", "-of", "GTiff"))
  dir
}

# Run before any test that loads a grid: PROJ caches grids it has opened
test_that("add_egm2008 fails clearly without the grid", {
  b <- read_csrs_sum(system.file("extdata", "example_base.sum",
    package = "geotreesgnss"))
  expect_error(add_egm2008(b, grid_dir = tempdir()), "not found")
  expect_error(add_egm2008(b[, -2]), "lat_deg")
  installed <- any(file.exists(file.path(sf::sf_proj_search_paths(),
    "us_nga_egm08_25.tif")))
  skip_if(installed, "EGM2008 grid installed")
  expect_error(add_egm2008(b, network = FALSE), "not available")
})

test_that("add_egm2008 converts ellipsoidal to orthometric heights", {
  dir <- fake_egm2008()
  b <- read_csrs_sum(system.file("extdata", "example_base.sum",
    package = "geotreesgnss"))
  e <- add_egm2008(b, grid_dir = dir)
  N <- b$lon_deg + 200 + 1000 * b$lat_deg
  expect_equal(e$geoid_height_m, N, tolerance = 1e-6)
  expect_equal(e$orthometric_height_m, b$ellipse_height_m - N, tolerance = 1e-6)
  expect_equal(e$ellipse_height_m, b$ellipse_height_m)
  expect_equal(e$geoid_model, "EGM2008")
  expect_equal(e$vertical_datum, "EGM2008")
  expect_equal(names(e), names(b))
  # Southern and eastern hemispheres; missing coordinates stay NA
  d <- data.frame(lat_deg = c(-12.5, NA), lon_deg = c(130.25, 1),
    ellipse_height_m = c(100, 10))
  e <- add_egm2008(d, grid_dir = dir)
  expect_equal(e$geoid_height_m[1], 130.25 + 200 - 12500, tolerance = 1e-6)
  expect_true(is.na(e$orthometric_height_m[2]))
})
