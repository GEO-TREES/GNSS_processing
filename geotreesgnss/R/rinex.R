# Input RINEX files named in a .pos header
# Internal functions; not exported.

# Locate an input file named in a .pos header. Emlid Studio writes absolute
# paths; if the data have moved (e.g. another computer), match the end of that
# path against the folders above the .pos file.
find_input <- function(path, pos_file) {
  if (is.na(path)) return(NA_character_)
  if (file.exists(path)) return(path)
  parts <- strsplit(path, "[/\\\\]")[[1]]
  parts <- parts[nzchar(parts)]
  anc <- dirname(pos_file)
  for (up in 0:8) {
    for (k in seq_len(min(length(parts), 6))) {
      cand <- do.call(file.path, as.list(c(anc, tail(parts, k))))
      if (file.exists(cand)) return(cand)
    }
    if (dirname(anc) == anc) break
    anc <- dirname(anc)
  }
  NA_character_
}

# RINEX observation files among the inputs: rover first, then base
is_obs_file <- function(f) grepl("(\\.[0-9]{2}[oO]|\\.obs|_MO\\.rnx)(\\.gz)?$", f)

read_rinex_header <- function(path) {
  empty <- list(version = NA_real_, receiver = NA_character_,
    antenna_type = NA_character_, antenna_height = NA_real_,
    approx_xyz = rep(NA_real_, 3), first_obs = as.POSIXct(NA), last_obs = as.POSIXct(NA))
  if (is.na(path)) return(empty)
  con <- file(path, "r")
  on.exit(close(con))
  hdr <- readLines(con, n = 300, warn = FALSE)
  end <- grep("END OF HEADER", hdr, fixed = TRUE)
  if (length(end)) hdr <- hdr[seq_len(end[1])]
  label <- function(lab) {
    l <- hdr[trimws(substr(hdr, 61, 80)) == lab]
    if (length(l)) l[1] else NA_character_
  }
  blank_na <- function(v) if (is.na(v) || !nzchar(v)) NA_character_ else v
  list(
    version = suppressWarnings(as.numeric(substr(label("RINEX VERSION / TYPE"), 1, 9))),
    receiver = blank_na(trimws(substr(label("REC # / TYPE / VERS"), 21, 40))),
    # Antenna type as in ANTEX: model (16 characters) and radome (4)
    antenna_type = blank_na(sub("\\s+$", "", substr(label("ANT # / TYPE"), 21, 40))),
    antenna_height = suppressWarnings(as.numeric(substr(label("ANTENNA: DELTA H/E/N"), 1, 14))),
    approx_xyz = rinex_numbers(label("APPROX POSITION XYZ"), 3),
    first_obs = rinex_time(label("TIME OF FIRST OBS")),
    last_obs = rinex_time(label("TIME OF LAST OBS"))
  )
}

rinex_numbers <- function(line, n) {
  if (is.na(line)) return(rep(NA_real_, n))
  v <- suppressWarnings(as.numeric(strsplit(trimws(substr(line, 1, 60)), "\\s+")[[1]]))
  if (length(v) < n) rep(NA_real_, n) else v[seq_len(n)]
}

# Time from a TIME OF FIRST/LAST OBS line (GPS time, treated as UTC)
rinex_time <- function(line) {
  v <- rinex_numbers(line, 6)
  if (anyNA(v)) return(as.POSIXct(NA))
  as.POSIXct(sprintf("%04d-%02d-%02d %02d:%02d:%09.6f", v[1], v[2], v[3], v[4], v[5], v[6]),
    format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
}

# Session information not in the .pos epochs: receivers, antenna heights, base ID
session_info <- function(pos_file, header) {
  obs <- header$inp_files[is_obs_file(header$inp_files)]
  rover_path <- find_input(obs[1], pos_file)
  base_path <- if (length(obs) > 1) find_input(obs[2], pos_file) else NA_character_
  rover <- read_rinex_header(rover_path)
  base <- read_rinex_header(base_path)
  list(
    rover_path = rover_path,
    rover_version = rover$version,
    rover_model = rover$receiver,
    rover_antenna_height = rover$antenna_height,
    base_id = if (length(obs) > 1) {
      tools::file_path_sans_ext(sub("(\\.gz)?$", "", basename(obs[2])))
    } else {
      NA_character_
    },
    base_model = base$receiver,
    base_antenna_height = base$antenna_height
  )
}

