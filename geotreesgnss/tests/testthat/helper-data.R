# Synthetic Emlid Studio style outputs for four invented survey points
# (written by data-raw/make_extdata.R):
#   0_0     ends with a long, consistent fix (reliable)
#   240_0   single solutions only (no fix or float)
#   500_0   several fixes that disagree, ends in float
#   740_500 few fixes (4%) and a final fixed run of 8 s
example_dir <- function() system.file("extdata", "example_site", package = "geotreesgnss")

example_files <- function(type = "all_solutions") {
  f <- list.files(example_dir(), "\\.pos$", recursive = TRUE, full.names = TRUE)
  f[basename(dirname(f)) == type]
}

point_of <- function(f) sub(".*/example_site/([0-9]+_[0-9]+)/.*", "\\1", f)

# Does the epoch pos2loc selected equal Emlid Studio's best solution in every
# field written to the .pos file (except the timestamp)?
matches_best <- function(res, k) {
  s <- res$summary[k, ]
  ep <- res$epochs[res$epochs$file_id == s$file_id & res$epochs$selected, ]
  best <- read_pos(sub("all_solutions", "best_solution", s$file))
  fields <- c("latitude.deg.", "longitude.deg.", "height.m.", "Q", "ns",
    "sdn.m.", "sde.m.", "sdu.m.", "sdne.m.", "sdeu.m.", "sdun.m.", "age.s.",
    "ratio")
  nrow(ep) == 1 && all(unlist(ep[fields]) == unlist(best[fields]))
}

# A minimal SINEX file with one station, built from the CSRS-PPP solution above
write_snx <- function(kind = c("COVA", "CORR", "none")) {
  kind <- match.arg(kind)
  xyz <- c(5993285.7503, -2181455.1296, 55300.5577)
  sd <- c(0.0048, 0.0031, 0.0029) / 1.96
  corr <- matrix(c(1, -0.3120, 0.1050, -0.3120, 1, -0.0870, 0.1050, -0.0870, 1), 3)
  cov <- corr * outer(sd, sd)
  est <- sprintf(" %5d %-6s %-4s  A    1 26:084:43200 m    2 %21.14e %11.5e",
    1:3, c("STAX", "STAY", "STAZ"), "BASE", xyz, sd)
  m <- if (kind == "COVA") cov else corr
  if (kind == "CORR") diag(m) <- sd
  mat <- c(sprintf(" %5d %5d %21.14e", 1, 1, m[1, 1]),
    sprintf(" %5d %5d %21.14e %21.14e", 2, 1, m[2, 1], m[2, 2]),
    sprintf(" %5d %5d %21.14e %21.14e %21.14e", 3, 1, m[3, 1], m[3, 2], m[3, 3]))
  lines <- c("%=SNX 2.01 AUS 26:090:00000 AUS 26:084:00000 26:085:00000 P 00003 0 S",
    "+SOLUTION/ESTIMATE",
    "*INDEX TYPE__ CODE PT SOLN _REF_EPOCH__ UNIT S __ESTIMATED VALUE____ _STD_DEV___",
    est, "-SOLUTION/ESTIMATE")
  if (kind != "none") {
    lines <- c(lines, paste0("+SOLUTION/MATRIX_ESTIMATE L ", kind),
      "*PARA1 PARA2 ____PARA2+0__________ ____PARA2+1__________ ____PARA2+2__________",
      mat, paste0("-SOLUTION/MATRIX_ESTIMATE L ", kind))
  }
  lines <- c(lines, "%ENDSNX")
  f <- tempfile(fileext = ".SNX")
  writeLines(lines, f)
  list(file = f, cov = cov)
}

# Minimal RINEX 3 observation header
write_rinex_obs <- function(path, height = 1.65, ant = "EMLRS4          NONE") {
  pad <- function(x, lab) paste0(formatC(x, width = -60, flag = "-"), lab)
  writeLines(c(
    pad("     3.03           OBSERVATION DATA    M", "RINEX VERSION / TYPE"),
    pad(sprintf("%-20s%-20s%-20s", "", "EMLID REACH RS4", "v1"), "REC # / TYPE / VERS"),
    pad(sprintf("%-20s%-20s", "", ant), "ANT # / TYPE"),
    pad(sprintf("%14.4f%14.4f%14.4f", height, 0, 0), "ANTENNA: DELTA H/E/N"),
    pad("", "END OF HEADER")), path)
  path
}
