# rtk_static() is tested with a stand-in for rnx2rtkp: a shell script that
# records its arguments and writes a small RTKLIB-style .pos file. The base
# position is made up.

fake_base <- data.frame(lat_deg = -1.234567891234, lon_deg = 100.123456789012,
  ellipse_height_m = 123.4567, base_position_source = "CSRS-PPP 5.15.5",
  reference_frame = "ITRF20", coordinate_epoch = 2026.8849)

fake_rnx2rtkp <- function(dir, solutions = TRUE) {
  exe <- file.path(dir, "fake_rnx2rtkp")
  body <- if (solutions) {
    c("printf '%% program   : RTKLIB ver.EX 2.5.1\\r\\n' > \"$out\"",
      "skip=0; for a in \"$@\"; do",
      "  if [ $skip = 1 ]; then skip=0; continue; fi",
      "  case \"$a\" in -k|-o) skip=1;; *) printf '%% inp file  : %s\\r\\n' \"$a\" >> \"$out\";; esac",
      "done",
      "printf '%% pos mode  : Static\\r\\n' >> \"$out\"",
      "printf '%% ref pos   : -1.234567891  100.123456789  123.4567\\r\\n' >> \"$out\"",
      "printf '%%\\r\\n%% (lat/lon/height=WGS84/ellipsoidal,Q=1:fix,2:float,3:sbas,4:dgps,5:single,6:ppp,ns=# of satellites)\\r\\n' >> \"$out\"",
      "printf '%%  GPST                  latitude(deg) longitude(deg)  height(m)   Q  ns   sdn(m)   sde(m)   sdu(m)  sdne(m)  sdeu(m)  sdun(m) age(s)  ratio\\r\\n' >> \"$out\"",
      "printf '2026/11/20 06:03:21.000   -1.233000000  100.124000000   120.0000   2  12   0.0100   0.0100   0.0200   0.0000   0.0000   0.0000   1.00    0.0\\r\\n' >> \"$out\"",
      "printf '2026/11/20 06:03:22.000   -1.233000010  100.124000010   120.0010   1  12   0.0050   0.0050   0.0100   0.0000   0.0000   0.0000   1.00    5.0\\r\\n' >> \"$out\"")
  } else {
    "printf '' > \"$out\""
  }
  writeLines(c("#!/bin/sh",
    "printf '%s\\n' \"$@\" > \"$(dirname \"$0\")/args.txt\"",
    "prev=; for a in \"$@\"; do [ \"$prev\" = -o ] && out=\"$a\"; prev=\"$a\"; done",
    body), exe)
  Sys.chmod(exe, "755")
  exe
}

setup_session <- function() {
  dir <- withr_tempdir()
  rov_dir <- file.path(dir, "rover data")   # space, as in Google Drive paths
  dir.create(rov_dir)
  rover <- write_rinex_obs(file.path(rov_dir, "Reach_rover_raw_1.26O"), 1.65)
  base <- write_rinex_obs(file.path(dir, "Reach_base_raw_1.26O"), 1.72)
  nav <- file.path(dir, "Reach_base_raw_1.26P")
  file.create(nav)
  list(dir = dir, rover = rover, base = base, nav = nav)
}

withr_tempdir <- function() {
  d <- tempfile("rtk")
  dir.create(d)
  d
}

read_conf <- function(f) {
  l <- readLines(f)
  l <- l[!startsWith(l, "#")]
  stats::setNames(trimws(sub("^[^=]*=", "", l)), trimws(sub("=.*", "", l)))
}

test_that("rtk_static writes an Emlid-like config and an annotated .pos", {
  s <- setup_session()
  exe <- fake_rnx2rtkp(s$dir)
  pos <- rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe, quiet = TRUE)

  expect_equal(unname(pos), file.path(dirname(s$rover), "rtklib",
    "Reach_rover_raw_1.pos"))
  conf <- read_conf(sub("\\.pos$", ".conf", pos))
  expect_equal(conf[["pos1-posmode"]], "static")
  expect_equal(conf[["pos1-soltype"]], "forward")
  expect_equal(conf[["pos1-frequency"]], "l1+l2+l5")
  expect_equal(conf[["pos1-elmask"]], "15.0")
  expect_equal(conf[["pos1-snrmask_L5"]], paste(rep(35, 9), collapse = ","))
  expect_equal(conf[["pos1-navsys"]], "63")          # no NavIC
  expect_equal(conf[["pos2-armode"]], "fix-and-hold")
  expect_equal(conf[["pos2-gloarmode"]], "fix-and-hold")
  expect_equal(conf[["pos2-bdsarmode"]], "on")
  expect_equal(conf[["out-solstatic"]], "all")
  # Base position at full precision; heights plus the RS4 L1 offset
  expect_equal(conf[["ant2-pos1"]], "-1.23456789123")
  expect_equal(conf[["ant2-pos2"]], "100.12345678901")
  expect_equal(conf[["ant1-antdelu"]], "1.7450")
  expect_equal(conf[["ant2-antdelu"]], "1.8150")
  expect_equal(conf[["ant1-anttype"]], "")

  # Inputs passed to rnx2rtkp: rover, base, then navigation
  args <- readLines(file.path(s$dir, "args.txt"))
  expect_equal(utils::tail(args, 3), c(s$rover, s$base, s$nav))

  h <- attr(read_pos(pos), "pos_header")
  expect_equal(h$base_source, "CSRS-PPP 5.15.5")
  expect_equal(h$ref_frame, "ITRF20")

  res <- pos2loc(pos)
  expect_equal(res$summary$base_position_source, "CSRS-PPP 5.15.5")
  expect_equal(res$summary$reference_frame, "ITRF20")
  expect_equal(res$summary$processing_software, "RTKLIB-EX 2.5.1")
  expect_equal(res$summary$rover_solution_status, "PPK Fixed")
  expect_equal(res$summary$rover_antenna_height_m, 1.65)
})

test_that("rtk_static options: heights, antenna, ANTEX and overrides", {
  s <- setup_session()
  exe <- fake_rnx2rtkp(s$dir)
  atx <- file.path(s$dir, "test.atx")
  file.create(atx)
  pos <- rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe, quiet = TRUE,
    rover_height = 2, antex = atx, systems = c("GPS", "Galileo"),
    snr_mask = NULL, options = list("pos2-arthres" = 2.5))
  conf <- read_conf(sub("\\.pos$", ".conf", pos))
  expect_equal(conf[["ant1-antdelu"]], "2.0000")       # no offset with ANTEX
  expect_equal(conf[["ant2-antdelu"]], "1.7200")
  expect_equal(conf[["ant1-anttype"]], "EMLRS4          NONE")
  expect_equal(conf[["file-rcvantfile"]], normalizePath(atx))
  expect_equal(conf[["pos1-navsys"]], "9")
  expect_equal(conf[["pos1-snrmask_r"]], "off")
  expect_false("pos1-snrmask_L1" %in% names(conf))
  expect_equal(conf[["pos2-arthres"]], "2.5")

  expect_error(rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe,
    quiet = TRUE), "exists")
  pos <- rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe, quiet = TRUE,
    overwrite = TRUE, antenna = 0.1)
  conf <- read_conf(sub("\\.pos$", ".conf", pos))
  expect_equal(conf[["ant1-antdelu"]], "1.7500")
  pos <- rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe, quiet = TRUE,
    overwrite = TRUE, base_antenna = "RS2")
  conf <- read_conf(sub("\\.pos$", ".conf", pos))
  expect_equal(conf[["ant1-antdelu"]], "1.7450")       # rover RS4
  expect_equal(conf[["ant2-antdelu"]], "1.8549")       # base RS2/RS2+
  expect_error(rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe,
    overwrite = TRUE, antenna = "XYZ"), "Unknown antenna")
})

test_that("rtk_static checks its inputs", {
  s <- setup_session()
  exe <- fake_rnx2rtkp(s$dir)
  expect_error(rtk_static(s$rover, s$base, fake_base, s$nav,
    rnx2rtkp = file.path(s$dir, "nope")), "rnx2rtkp not found")
  expect_error(rtk_static(s$rover, c(s$base, s$base, s$base), fake_base, s$nav,
    rnx2rtkp = exe), "length 1")
  expect_error(rtk_static(s$rover, s$base, fake_base[, 1:2], s$nav, rnx2rtkp = exe),
    "ellipse_height_m")
  no_h <- write_rinex_obs(file.path(s$dir, "no_height.26O"), height = NA)
  expect_error(rtk_static(s$rover, no_h, fake_base, s$nav, rnx2rtkp = exe),
    "No antenna height")
  expect_error(rtk_static(s$rover, s$base, fake_base, rnx2rtkp = exe),
    "Give `nav`")
  expect_error(rtk_static(s$rover, s$base, fake_base,
    file.path(s$dir, "missing.26P"), rnx2rtkp = exe), "missing.26P")
})

test_that("rtk_static warns when rnx2rtkp gives no solutions", {
  s <- setup_session()
  exe <- fake_rnx2rtkp(s$dir, solutions = FALSE)
  expect_warning(rtk_static(s$rover, s$base, fake_base, s$nav, rnx2rtkp = exe,
    quiet = TRUE), "no solutions")
})

test_that("the bundled rnx2rtkp processes RTKLIB's sample data", {
  exe <- bundled_rnx2rtkp()
  skip_if(!nzchar(exe), "rnx2rtkp not built")
  d <- system.file("extdata", "rtklib_sample", package = "geotreesgnss")
  tmp <- withr_tempdir()
  file.copy(list.files(d, full.names = TRUE), tmp)
  # RTKLIB's published position of the base station (ECEF, m)
  llh <- ecef_to_llh(c(-3978241.958, 3382840.234, 3649900.853))
  bp <- data.frame(lat_deg = llh[1], lon_deg = llh[2], ellipse_height_m = llh[3])
  pos <- rtk_static(file.path(tmp, "07590920.05o"), file.path(tmp, "30400920.05o"),
    bp, nav = file.path(tmp, "07590920.05n"), antenna = 0, frequencies = 2, systems = c("GPS", "GLONASS"),
    snr_mask = NULL, quiet = TRUE)
  x <- read_pos(pos)
  expect_gt(mean(x$Q == 1), 0.9)
  res <- pos2loc(pos)
  expect_equal(res$summary$rover_solution_status, "PPK Fixed")
  expect_equal(res$summary$baseline_length_m, 3334.67, tolerance = 1e-4)
  expect_match(res$summary$processing_software, "^RTKLIB-EX")
})

test_that("cors_position converts and propagates coordinates", {
  cp <- cors_position("TEST", lat = -1.5, lon = 100.25, height = 50,
    frame = "ITRF2020", epoch = 2020, ve = 0.03, vn = 0.01, vu = 0.002)
  llh <- ecef2llh(c(cp$x_m, cp$y_m, cp$z_m))
  expect_equal(llh, c(-1.5, 100.25, 50), tolerance = 1e-9)
  # Velocity is horizontal speed in ECEF
  expect_equal(sqrt(cp$vx_m_yr^2 + cp$vy_m_yr^2 + cp$vz_m_yr^2), sqrt(0.03^2 + 0.01^2 + 0.002^2))
  # Six years later the station has moved 6 * velocity
  bp <- propagate_cors(cp, as.POSIXct("2026-01-01", tz = "UTC"))
  d <- llh2ecef(bp$lat_deg, bp$lon_deg, bp$ellipse_height_m) - c(cp$x_m, cp$y_m, cp$z_m)
  expect_equal(sqrt(sum(d^2)), 6 * sqrt(0.03^2 + 0.01^2 + 0.002^2), tolerance = 1e-3)
  expect_equal(bp$coordinate_epoch, 2026)
  expect_match(bp$base_position_source, "CORS TEST \\(ITRF2020 epoch 2020\\)")
  expect_error(cors_position("X"), "Give")
})

test_that("cors_static runs rtk_static with CORS settings", {
  s <- setup_session()
  exe <- fake_rnx2rtkp(s$dir)
  cp <- cors_position("TEST", lat = -1.234567891234, lon = 100.123456789012,
    height = 123.4567, frame = "ITRF2020", epoch = 2026.8849)
  expect_message(pos <- cors_static(s$rover, s$base, cp, s$nav, rnx2rtkp = exe, quiet = TRUE,
    long_baseline = FALSE), "phase-centre offset of 0")
  expect_true(file.exists(pos))
  expect_equal(basename(dirname(pos)), "cors")
  conf <- read_conf(sub("\\.pos$", ".conf", pos))
  expect_equal(unname(conf["pos1-soltype"]), "combined")
  expect_equal(as.numeric(conf["ant2-antdelu"]), 1.72)   # no RS4 offset on the CORS
  expect_equal(as.numeric(conf["ant1-antdelu"]), 1.65 + 0.095)
  expect_match(readLines(file.path(s$dir, "args.txt")), "^-ti$", all = FALSE)

  pos2 <- cors_static(s$rover, s$base, cp, s$nav, rnx2rtkp = exe, quiet = TRUE,
    long_baseline = TRUE, cors_antenna = 0.1, overwrite = TRUE)
  conf <- read_conf(sub("\\.pos$", ".conf", pos2))
  expect_equal(unname(conf["pos1-tropopt"]), "est-ztd")
  expect_equal(unname(conf["pos2-gloarmode"]), "off")
  expect_equal(as.numeric(conf["ant2-antdelu"]), 1.72 + 0.1)
  expect_error(cors_static(s$rover, s$base, cp, s$nav, filter = "forward"), "set by cors_static")
  expect_error(cors_static(s$rover, s$base, data.frame(a = 1), s$nav), "cors_position\\(\\)")

  b <- suppressWarnings(pos_base_position(pos2))
  expect_equal(nrow(b), 1)
  expect_true(all(c("lat_deg", "lon_deg", "ellipse_height_m", "base_position_source",
    "reference_frame", "reliable") %in% names(b)))
  expect_match(b$base_position_source, "CORS TEST")
  # Usable as a base position
  expect_equal(nrow(base_positions(b, 1)), 1)
})
