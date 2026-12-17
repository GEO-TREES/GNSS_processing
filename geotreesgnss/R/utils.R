# Helpers
# Internal functions; not exported.

utm_epsg_for <- function(lon, lat) {
  zone <- (floor((lon + 180) / 6) %% 60) + 1
  ifelse(lat < 0, 32700, 32600) + zone
}

epsg_label <- function(epsg) {
  if (epsg %in% 32601:32660) return(paste0(epsg - 32600, "N"))
  if (epsg %in% 32701:32760) return(paste0(epsg - 32700, "S"))
  NA_character_
}

rms <- function(v) sqrt(mean(v^2, na.rm = TRUE))

# Decimal year, e.g. 2026.8849, for the coordinate epoch
decimal_year <- function(t) {
  y <- as.integer(format(t, "%Y", tz = "UTC"))
  y0 <- as.POSIXct(paste0(y, "-01-01"), tz = "UTC")
  y1 <- as.POSIXct(paste0(y + 1, "-01-01"), tz = "UTC")
  y + as.numeric(difftime(t, y0, units = "secs")) /
    as.numeric(difftime(y1, y0, units = "secs"))
}

software_name <- function(program) {
  if (is.na(program)) return(NA_character_)
  program <- sub("^ES\\b", "Emlid Studio", program)
  sub("^RTKLIB ver\\.EX\\b", "RTKLIB-EX", program)
}

# GEO-TREES rover_solution_status from the most common quality flag used
solution_status <- function(q, pos_mode, has_base) {
  if (length(q) == 0) return(NA_character_)
  q_mode <- as.integer(names(which.max(table(q))))
  rel <- if (!is.na(pos_mode) && grepl("ppp", pos_mode, ignore.case = TRUE)) {
    "PPP"
  } else if (has_base) {
    "PPK"
  } else {
    NA_character_   # no base in header: can't tell PPK from RTK
  }
  label <- function(x) if (is.na(rel)) x else paste(rel, x)
  switch(as.character(q_mode),
    "1" = label("Fixed"),
    "2" = label("Float"),
    "3" = "SBAS",
    "4" = "DGPS",
    "5" = "Single/Autonomous",
    "6" = "PPP",
    NA_character_)
}

# Default IDs: path relative to the files' common parent folder, minus extension,
# so identically-named files in different folders stay distinct
relative_ids <- function(files) {
  parts <- strsplit(normalizePath(files, mustWork = FALSE), "/", fixed = TRUE)
  n_common <- 0
  if (length(parts) > 1) {
    min_len <- min(lengths(parts)) - 1
    while (n_common < min_len &&
      length(unique(vapply(parts, `[`, "", n_common + 1))) == 1) {
      n_common <- n_common + 1
    }
  } else {
    n_common <- length(parts[[1]]) - 1
  }
  ids <- vapply(parts, function(p) paste(p[-seq_len(n_common)], collapse = "/"), "")
  tools::file_path_sans_ext(ids)
}


