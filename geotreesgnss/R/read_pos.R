# Reading RTKLIB-style .pos files
# Internal functions; not exported.

# RTKLIB solution quality flags (Q = 1..6) and their rank, best first.
# PPP (6) ranks after float.
q_labels <- c("fix", "float", "sbas", "dgps", "single", "ppp")
q_rank <- c(1, 2, 4, 5, 6, 3)


# Finds the column header line instead of assuming a fixed number of header
# lines, which varies with processing options.
read_pos <- function(file) {
  lines <- readLines(file, warn = FALSE)

  hdr_idx <- grep("^%\\s+(GPST|UTC|JST)\\b", lines)
  if (length(hdr_idx) == 0) {
    stop("No column header line found in ", file)
  }
  hdr_idx <- hdr_idx[length(hdr_idx)]
  hdr <- strsplit(trimws(sub("^%", "", lines[hdr_idx])), "\\s+")[[1]]

  if (!all(c("latitude(deg)", "longitude(deg)", "height(m)") %in% hdr)) {
    stop("Expected lat/lon/height in decimal degrees in ", file,
      " (found: ", paste(hdr[-1], collapse = " "), "). ",
      "Re-export with 'lat/lon/height' and decimal degree output.")
  }

  body <- lines[seq_along(lines) > hdr_idx]
  body <- body[!grepl("^%", body) & nzchar(trimws(body))]
  if (length(body) == 0) {
    warning("No solutions in ", file)
    return(NULL)
  }

  # The time column is two fields in the data (date + time, or week + seconds)
  x <- read.table(text = body, header = FALSE,
    col.names = c("date", "time", hdr[-1]),
    check.names = TRUE, stringsAsFactors = FALSE)

  x$time_system <- hdr[1]
  x$datetime <- as.POSIXct(paste(x$date, x$time),
    format = "%Y/%m/%d %H:%M:%OS", tz = "UTC")
  x$Q_fac <- factor(x$Q, levels = seq_along(q_labels), labels = q_labels)
  attr(x, "pos_header") <- parse_pos_header(lines[seq_len(hdr_idx)], hdr[1])
  x
}


# Header metadata: observation start/end, base (reference) position, height
# type and positioning mode, where present
parse_pos_header <- function(hdr_lines, time_system) {
  field <- function(key) {
    l <- grep(paste0("^%\\s*", key, "\\s*:"), hdr_lines, value = TRUE)
    if (length(l) == 0) return(NA_character_)
    trimws(sub("^[^:]*:", "", l[1]))
  }
  parse_time <- function(v) {
    if (is.na(v)) return(as.POSIXct(NA))
    t <- as.POSIXct(sub("^(\\S+ \\S+).*", "\\1", v),
      format = "%Y/%m/%d %H:%M:%OS", tz = "UTC")
    to_utc(t, time_system)
  }

  ref <- suppressWarnings(as.numeric(strsplit(field("ref pos"), "\\s+")[[1]]))
  if (length(ref) != 3 || anyNA(ref)) {
    ref <- rep(NA_real_, 3)
  } else if (any(abs(ref[1:2]) > 400)) {
    ref <- ecef_to_llh(ref)   # reference position given as ECEF XYZ
  }

  list(
    obs_start = parse_time(field("obs start")),
    obs_end = parse_time(field("obs end")),
    ref_lat = ref[1], ref_lon = ref[2], ref_height = ref[3],
    height_type = if (any(grepl("height=[^,)]*geodetic", hdr_lines))) {
      "orthometric"
    } else {
      "ellipsoidal"
    },
    pos_mode = field("pos mode"),
    program = field("program"),
    inp_files = trimws(sub("^[^:]*:", "",
      grep("^%\\s*inp file\\s*:", hdr_lines, value = TRUE))),
    # Added by rtk_static(): base position source and its reference frame
    base_source = field("base src"),
    ref_frame = sub("\\s*\\(.*$", "", field("ref frame")),
    frame = {
      m <- regmatches(hdr_lines, regexpr("height=[A-Za-z0-9]+", hdr_lines))
      if (length(m)) sub("height=", "", m[1]) else NA_character_
    }
  )
}



# GPS time runs ahead of UTC by the leap seconds accumulated since 1980
to_utc <- function(t, time_system) {
  if (!identical(time_system, "GPST")) return(t)
  leaps <- as.POSIXct(c("2006-01-01", "2009-01-01", "2012-07-01", "2015-07-01",
    "2017-01-01"), tz = "UTC")
  offset <- 13 + findInterval(as.numeric(t), as.numeric(leaps))
  t - offset
}

# ECEF XYZ (m) to WGS84 lat/lon (deg) and ellipsoidal height (m)
ecef_to_llh <- function(xyz) {
  a <- 6378137
  f <- 1 / 298.257223563
  e2 <- f * (2 - f)
  p <- sqrt(xyz[1]^2 + xyz[2]^2)
  lon <- atan2(xyz[2], xyz[1])
  lat <- atan2(xyz[3], p * (1 - e2))
  for (k in 1:10) {
    N <- a / sqrt(1 - e2 * sin(lat)^2)
    h <- p / cos(lat) - N
    lat <- atan2(xyz[3], p * (1 - e2 * N / (N + h)))
  }
  c(lat * 180 / pi, lon * 180 / pi, h)
}

