test_that("read_csrs_sum records the orbit product and vertical datum", {
  b <- read_csrs_sum(system.file("extdata", "example_base.sum",
    package = "geotreesgnss"))
  expect_equal(b$processing_mode, "STATIC")
  expect_equal(b$orbit_product, "final")
  expect_equal(b$vertical_datum, "CGVD2013")
  expect_equal(b$geoid_model, "CGG2013a")
  expect_true(is.na(b$orthometric_height_m))   # outside the geoid grid
  expect_true(is.na(b$geoid_height_m))
  # CSRS-PPP and AUSPOS results can be combined
  expect_equal(names(b), names(read_auspos_snx(write_snx("COVA")$file)))
})

test_that("csrs_orbit_product reads IGS long product names", {
  sp3 <- function(x) paste("SP3", x)
  expect_equal(csrs_orbit_product(sp3("EMR0MGBRAP_20260830000_01D_05M_ORB.SP3")), "rapid")
  expect_equal(csrs_orbit_product(sp3(c("EMR0MGBULT_20260830000_02D_05M_ORB.SP3",
    "EMR0MGBRAP_20260840000_01D_05M_ORB.SP3"))), "ultra-rapid+rapid")
  expect_equal(csrs_orbit_product(sp3("emr23456.sp3")), "unknown")
  expect_true(is.na(csrs_orbit_product("VER 5.14.0")))
})

# A stand-in for the CSRS-PPP service: records the submitted form and
# answers submit -> key, status -> processing then done, file -> a zip holding
# the example .sum file (or `results`)
mock_csrs <- function(env, results = NULL, submit_reply = "KEY123",
    status = c("processing", "done")) {
  if (is.null(results)) {
    d <- tempfile()
    dir.create(d)
    file.copy(system.file("extdata", "example_base.sum",
      package = "geotreesgnss"), file.path(d, "base.sum"))
    writeLines("pos", file.path(d, "base.pos"))
    results <- tempfile(fileext = ".zip")
    utils::zip(results, file.path(d, c("base.sum", "base.pos")), flags = "-jq")
  }
  env$n_status <- 0
  function(req) {
    path <- sub("^https://[^/]+", "", sub("\\?.*", "", req$url))
    if (endsWith(path, "/submit")) {
      env$form <- req$body$data
      env$headers <- req$headers
      env$ua <- req$options$useragent
      httr2::response(200, req$url, body = charToRaw(submit_reply))
    } else if (endsWith(path, "/results/status")) {
      env$n_status <- env$n_status + 1
      env$status_url <- req$url
      s <- status[min(env$n_status, length(status))]
      httr2::response(200, req$url, body = charToRaw(s))
    } else if (endsWith(path, "/results/file")) {
      env$file_url <- req$url
      httr2::response(200, req$url, body = readBin(results, "raw", file.size(results)))
    } else {
      httr2::response(404, req$url)
    }
  }
}

test_that("csrs_ppp submits in static ITRF mode and reads the results", {
  dir <- tempfile()
  dir.create(dir)
  rnx <- file.path(dir, "base.26O")
  writeLines("RINEX", rnx)
  env <- new.env()
  httr2::local_mocked_responses(mock_csrs(env))

  b <- suppressMessages(csrs_ppp(rnx, "me@example.org", poll_s = 0))
  form <- vapply(env$form[names(env$form) != "rfile_upload"], function(x) {
    if (is.raw(x)) rawToChar(x) else as.character(x)
  }, "")
  expect_equal(form[["process_type"]], "Static")
  expect_equal(form[["sysref"]], "ITRF")
  expect_equal(form[["user_name"]], "me@example.org")
  expect_equal(form[["return_email"]], "me@example.org")
  expect_equal(form[["nad83_epoch"]], "CURR")
  expect_s3_class(env$form$rfile_upload, "form_file")
  expect_equal(env$form$rfile_upload$type, "text/plain")
  expect_equal(env$headers$Accept, "*/*")
  expect_equal(env$ua, "CSRS-PPP access via Python Browser Emulator")
  expect_equal(env$n_status, 2)
  expect_match(env$file_url, "id=KEY123", fixed = TRUE)

  expect_equal(b$easting_utm_m, 611203.621)
  expect_equal(b$orbit_product, "final")
  expect_equal(b$csrs_key, "KEY123")
  expect_equal(b$rinex, rnx)
  expect_true(file.exists(b$pos_file))
  expect_equal(basename(b$results_dir), "base.26O_csrs-ppp")
  # The results zip is deleted once unzipped and read
  expect_false(file.exists(file.path(dir, "base.26O_csrs-ppp.zip")))
  expect_true(file.exists(file.path(b$results_dir, "base.sum")))
})

test_that("csrs_ppp reports refusals, processing errors and rapid orbits", {
  dir <- tempfile()
  dir.create(dir)
  rnx <- file.path(dir, "base.26O")
  writeLines("RINEX", rnx)

  httr2::local_mocked_responses(mock_csrs(new.env(),
    submit_reply = "Invalid user name"))
  expect_error(suppressMessages(csrs_ppp(rnx, "me@example.org")),
    "did not accept.*Invalid user name")

  # HTTP errors show the service's message
  httr2::local_mocked_responses(function(req) {
    httr2::response(406, req$url, headers = list(`Content-Type` = "text/html"),
      body = charToRaw("<html><body><h1>Not Acceptable</h1><p>Bad client</p></body></html>"))
  })
  expect_error(suppressMessages(csrs_ppp(rnx, "me@example.org")),
    "Bad client.*uploaded anyway")

  httr2::local_mocked_responses(mock_csrs(new.env(), status = "error"))
  expect_error(suppressMessages(csrs_ppp(rnx, "me@example.org")),
    "reported an error")

  httr2::local_mocked_responses(mock_csrs(new.env(), status = "processing"))
  expect_error(suppressMessages(csrs_ppp(rnx, "me@example.org", wait_min = 0,
    poll_s = 0)), "had not finished")

  # A download that isn't a zip is kept for inspection
  bad <- tempfile(fileext = ".zip")
  writeLines("not a zip", bad)
  httr2::local_mocked_responses(mock_csrs(new.env(), results = bad))
  expect_error(suppressMessages(csrs_ppp(rnx, "me@example.org", poll_s = 0)),
    "not a zip file")
  expect_true(file.exists(file.path(dir, "base.26O_csrs-ppp.zip")))

  # Results processed with rapid orbits give a warning
  d <- tempfile()
  dir.create(d)
  lines <- readLines(system.file("extdata", "example_base.sum",
    package = "geotreesgnss"))
  writeLines(sub("MGBFIN_", "MGBRAP_", lines), file.path(d, "base.sum"))
  z <- tempfile(fileext = ".zip")
  utils::zip(z, file.path(d, "base.sum"), flags = "-jq")
  httr2::local_mocked_responses(mock_csrs(new.env(), results = z))
  expect_warning(b <- suppressMessages(csrs_ppp(rnx, "me@example.org", poll_s = 0)),
    "rapid orbits")
  expect_equal(b$orbit_product, "rapid")
})

test_that("csrs_ppp zips large files and checks the email", {
  dir <- tempfile()
  dir.create(dir)
  rnx <- file.path(dir, "base.26O")
  writeLines(rep(strrep("0", 100), 2e4), rnx)   # ~2 MB, compresses well
  env <- new.env()
  httr2::local_mocked_responses(mock_csrs(env))

  expect_message(b <- csrs_ppp(rnx, "me@example.org", max_mb = 1, poll_s = 0),
    "zipping")
  expect_equal(basename(env$form$rfile_upload$path), "base.26O.zip")
  # The temporary zip is removed; the original and other files are untouched
  expect_false(file.exists(env$form$rfile_upload$path))
  expect_true(file.exists(rnx))
  expect_false(file.exists(file.path(dir, "base.26O.zip")))

  # intermediate = TRUE keeps both zips in out_dir
  expect_message(csrs_ppp(rnx, "me@example.org", max_mb = 1, poll_s = 0,
    intermediate = TRUE), "zipping")
  expect_true(file.exists(file.path(dir, "base.26O.zip")))
  expect_true(file.exists(file.path(dir, "base.26O_csrs-ppp.zip")))
  # ...without overwriting an existing file
  expect_warning(suppressMessages(csrs_ppp(rnx, "me@example.org", max_mb = 1,
    poll_s = 0, intermediate = TRUE)), "already exists")

  set.seed(1)
  writeLines(vapply(1:2e4, function(i) paste(sample(c(letters, 0:9), 100, TRUE),
    collapse = ""), ""), rnx)                     # ~2 MB, doesn't compress
  expect_error(suppressMessages(csrs_ppp(rnx, "me@example.org", max_mb = 1)),
    "Truncate")
  expect_error(csrs_ppp(rnx, "not an email"), "email")
})
