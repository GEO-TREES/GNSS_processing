# Generate the synthetic example data in inst/extdata
# Run from the package folder: Rscript data-raw/make_extdata.R
#
# All positions are invented. The example site is in the Atlantic Ocean
# (0.5 N, 20 W), so no file describes a real plot or base station.

set.seed(20260101)

out <- "inst/extdata"

# Geodetic (GRS80) to ECEF
llh2xyz <- function(lat, lon, h) {
  a <- 6378137
  f <- 1 / 298.257222101
  e2 <- f * (2 - f)
  phi <- lat * pi / 180
  lam <- lon * pi / 180
  n <- a / sqrt(1 - e2 * sin(phi)^2)
  c((n + h) * cos(phi) * cos(lam), (n + h) * cos(phi) * sin(lam),
    (n * (1 - e2) + h) * sin(phi))
}

# GPS week and seconds of week of a GPST time
gps_week <- function(t) {
  s <- as.numeric(difftime(t, as.POSIXct("1980-01-06", tz = "UTC"), units = "secs"))
  c(week = s %/% 604800, sow = s %% 604800)
}

# Invented field base-station and its CSRS-PPP style position
base <- list(lat = 0.500123456, lon = -20.000654321, h = 52.3456)


# Emlid Studio style "all solutions" and "best solution" .pos files ----

# q: data frame of runs (Q = 1 fix, 2 float, 5 single; n = epochs). Each
# fixed run has its own offset (m), so that wrong fixes can be imitated.
make_pos <- function(dir, stamp, start, truth, runs, step = 2, single_file = NULL) {
  q <- rep(runs$Q, runs$n)
  n <- length(q)
  t <- as.POSIXct(start, tz = "UTC") + (seq_len(n) - 1) * step + 0.2

  # East, north, up errors (m)
  walk <- function(sd, rho = 0.98) {
    as.numeric(stats::filter(stats::rnorm(n, 0, sd * sqrt(1 - rho^2)), rho,
      method = "recursive"))
  }
  off <- rep(runs$offset, runs$n)
  err <- cbind(e = walk(0.6), n = walk(0.6), u = walk(1.5))
  err[q == 5, ] <- err[q == 5, ] * 4
  fix <- q == 1
  err[fix, ] <- cbind(stats::rnorm(sum(fix), 0, 0.004) + off[fix],
    stats::rnorm(sum(fix), 0, 0.004) - off[fix] / 2,
    stats::rnorm(sum(fix), 0, 0.009) + off[fix] * 2)

  lat <- truth$lat + err[, "n"] / 110574
  lon <- truth$lon + err[, "e"] / (111320 * cos(truth$lat * pi / 180))
  h <- truth$h + err[, "u"]

  ns <- ifelse(q == 1, sample(7:12, n, TRUE), ifelse(q == 2, sample(5:9, n, TRUE),
    sample(3:6, n, TRUE)))
  sd <- ifelse(q == 1, 0.003, ifelse(q == 2, 0.4, 2)) * stats::runif(n, 0.7, 1.5)
  ratio <- ifelse(q == 1, stats::runif(n, 3, 60), ifelse(q == 2,
    stats::runif(n, 1, 2.9), 0))

  body <- sprintf(
    "%s %14.9f %14.9f %10.4f %3d %3d %8.4f %8.4f %8.4f %8.4f %8.4f %8.4f %6.2f %6.1f",
    paste0(format(t, "%Y/%m/%d %H:%M:"), sprintf("%06.3f", as.numeric(format(t, "%OS3")))),
    lat, lon, h, q, ns, sd, sd * 1.2, sd * 2.5, sd / 4, sd / 3, -sd / 5, 0, ratio)

  w0 <- gps_week(t[1])
  w1 <- gps_week(t[n])
  header <- c(
    "% program   : ES 1.12",
    sprintf("%% inp file  : Reach_rover_raw_%s.26O", stamp),
    sprintf("%% inp file  : Reach_rover_raw_%s.26P", stamp),
    "% inp file  : Reach_base_raw_20260101120000.26O",
    sprintf("%% obs start : %s GPST (week%d %.1fs)",
      format(t[1], "%Y/%m/%d %H:%M:%OS1"), w0["week"], w0["sow"]),
    sprintf("%% obs end   : %s GPST (week%d %.1fs)",
      format(t[n], "%Y/%m/%d %H:%M:%OS1"), w1["week"], w1["sow"]),
    sprintf("%% ref pos   : %.9f %.9f %9.4f", base$lat, base$lon, base$h),
    "%",
    paste0("% (lat/lon/height=WGS84/ellipsoidal,Q=1:fix,2:float,3:sbas,4:dgps,",
      "5:single,6:ppp,ns=# of satellites)"),
    paste0("%  GPST                  latitude(deg) longitude(deg)  height(m)   Q  ns",
      "   sdn(m)   sde(m)   sdu(m)  sdne(m)  sdeu(m)  sdun(m) age(s)  ratio"))

  if (!is.null(single_file)) {
    writeLines(c(header, body), single_file)
    return(invisible(single_file))
  }
  # Emlid Studio's best solution: the last epoch of the best quality present
  best <- max(which(q == min(q)))
  for (type in c("all_solutions", "best_solution")) {
    d <- file.path(dir, type)
    dir.create(d, recursive = TRUE, showWarnings = FALSE)
    writeLines(c(header, if (type == "all_solutions") body else body[best]),
      file.path(d, sprintf("Reach_rover_raw_%s.pos", stamp)))
  }
}

runs <- function(Q, n, offset = 0) data.frame(Q = Q, n = n, offset = offset)
site <- file.path(out, "example_site")
unlink(site, recursive = TRUE)

# 0_0: ends with a long, consistent fix (reliable)
make_pos(file.path(site, "0_0"), "20260102140000", "2026-01-02 14:00:18",
  list(lat = 0.501000000, lon = -20.001000000, h = 48.2),
  runs(c(2, 5, 2, 1, 2, 1), c(120, 3, 60, 25, 92, 600)))

# 240_0: single solutions only
make_pos(file.path(site, "240_0"), "20260103090000", "2026-01-03 09:00:18",
  list(lat = 0.501000000, lon = -19.998844000, h = 47.1),
  runs(5, 900))

# 500_0: several fixes that disagree (wrong fixes), ends in float
make_pos(file.path(site, "500_0"), "20260103110000", "2026-01-03 11:00:18",
  list(lat = 0.501000000, lon = -19.996508000, h = 45.6),
  runs(c(5, 2, 1, 2, 1, 5, 1, 2, 5, 1, 2),
    c(40, 180, 45, 90, 160, 50, 30, 120, 20, 1, 164),
    c(0, 0, 0, 0, 0.35, 0, -0.6, 0, 0, 1.1, 0)))

# 740_500: few fixes (4%), final fixed run of 8 s
make_pos(file.path(site, "740_500"), "20260102160000", "2026-01-02 16:00:18",
  list(lat = 0.505522000, lon = -19.994352000, h = 51.9),
  runs(c(2, 5, 2, 1, 5, 2, 1, 2, 5, 1, 2),
    c(200, 60, 150, 20, 80, 120, 12, 100, 40, 4, 114),
    c(0, 0, 0, 0.2, 0, 0, -0.3, 0, 0, 0.5, 0)))

# A short, mostly fixed session in one file
make_pos(NULL, "20260104100000", "2026-01-04 10:00:18",
  list(lat = 0.502500000, lon = -20.000500000, h = 49.5),
  runs(c(1, 2, 1, 5, 1), c(200, 4, 120, 16, 260)), step = 1,
  single_file = file.path(out, "example_short.pos"))


# CSRS-PPP style summary file ----

xyz <- llh2xyz(base$lat, base$lon, base$h)
apr <- xyz + c(-0.612, 3.845, -1.204)
dms <- function(x, w) {
  s <- abs(x) * 3600
  d <- s %/% 3600
  m <- (s - d * 3600) %/% 60
  sprintf(paste0("%", w, "s %2d %8.5f"), paste0(if (x < 0) "-" else "", d), m,
    s - d * 3600 - m * 60)
}
utm <- sf::st_coordinates(sf::st_transform(sf::st_sfc(sf::st_point(c(base$lon,
  base$lat)), crs = 4326), 32627))

sum_lines <- c(
  "HDR GRP CANADIAN GEODETIC SURVEY, SURVEYOR GENERAL BRANCH, NATURAL RESOURCES CANADA",
  "HDR EMA geodeticinformation-informationgeodesique@nrcan-rncan.gc.ca",
  "VER 5.14.0 (2025-08-07)",
  "NOW 2026-01-20 09:00:00.00",
  "RNX Reach_base_raw_20260101120000.26O",
  "MKR BASE",
  "MOD STATIC",
  "BEG 2026-01-01 12:00:30.00",
  "END 2026-01-02 12:00:00.00",
  "INT 30.00",
  "EPO 2880 2880 2880",
  "EXE 35 sec",
  "OBS G C1C C2X L1C L2X",
  "OBS R C1C C2C L1C L2C",
  "SP3 EMR0MGBFIN_20260010000_01D_05M_ORB.SP3",
  "SP3 EMR0MGBFIN_20260020000_01D_05M_ORB.SP3",
  "CLK EMR0MGBFIN_20260010000_01D_30S_CLK.CLK",
  "CLK EMR0MGBFIN_20260020000_01D_30S_CLK.CLK",
  "ATX igs20_2408_nrcan.atx",
  "ELV 7.5",
  "TZD VMF1",
  "REC EMLID REACH RS4",
  "ANT EMLRS4          NONE",
  "ARP    0.000    0.000    1.650",
  "IAR GPS 86.20%",
  "IAR GLO OFF",
  "IAR ALL 86.20%",
  "AVF 1.000",
  "APR RINEX",
  "ELL GRS80",
  paste("POS CRD  SYST        EPOCH          A_PRIORI         ESTIMATED",
    "      DIFF SIGMA(95%) CORRELATIONS"),
  sprintf("POS   X IGc20 26:002:00015 %18.4f %17.4f %10.4f     0.0048  1.0000",
    apr[1], xyz[1], xyz[1] - apr[1]),
  sprintf("POS   Y IGc20 26:002:00015 %18.4f %17.4f %10.4f     0.0031 -0.3120  1.0000",
    apr[2], xyz[2], xyz[2] - apr[2]),
  sprintf("POS   Z IGc20 26:002:00015 %18.4f %17.4f %10.4f     0.0029  0.1050 -0.0870  1.0000",
    apr[3], xyz[3], xyz[3] - apr[3]),
  sprintf("POS LAT IGc20 26:002:00015 %s %s    -1.2040     0.0029  1.0000",
    dms(base$lat - 1.204 / 110574 * -1, 5), dms(base$lat, 5)),
  sprintf("POS LON IGc20 26:002:00015 %s %s     3.4040     0.0036  0.0410  1.0000",
    dms(base$lon - 3.404 / 111320, 5), dms(base$lon, 5)),
  sprintf("POS HGT IGc20 26:002:00015 %17.4f %17.4f    -1.8790     0.0142  0.1530  0.0380  1.0000",
    base$h + 1.879, base$h),
  "PRJ TYPE ZONE    EASTING     NORTHING   SCALE_POINT   SCALE_COMBINED HEMISPHERE",
  sprintf("PRJ  UTM   27 %10.3f %12.3f    0.99962345       0.99961524          N",
    utm[1, "X"], utm[1, "Y"]),
  "OHT     SYST    MODEL             HEIGHT",
  "OHT CGVD2013 CGG2013a OUTSIDE_GRID_LIMIT",
  "GHT OUTSIDE_GRID_LIMIT",
  "RES G C1C 0.912  ",
  "RES G C2X 0.803  ",
  "RES G L1C 0.004  ",
  "RES G L2X 0.003  ",
  "RES R C1C 2.104  ",
  "RES R C2C 1.287  ",
  "RES R L1C 0.004  ",
  "RES R L2C 0.003  ")
writeLines(sum_lines, file.path(out, "example_base.sum"))
