# Submit RINEX to NRCan CSRS-PPP and read the results

#' Process base-station RINEX with NRCan CSRS-PPP
#'
#' Submits RINEX observation files to the Natural Resources Canada CSRS-PPP
#' service, waits for processing, downloads and unzips the results, and reads
#' the coordinates with [read_csrs_sum()]. Processing follows the GEO-TREES
#' protocol: static mode, ITRF reference frame, coordinates at the epoch of
#' observation.
#'
#' @section How submission works:
#' `csrs_ppp()` talks to the CSRS-PPP web service directly from R (with
#' \pkg{httr2}), using the same interface as NRCan's batch script
#' `csrs_ppp_auto.py` (version 1.6.1, Open Government Licence - Canada): the
#' RINEX file is posted to `<service>/submit`, which returns a key;
#' `<service>/results/status?id=<key>` is polled until it reports `done`; the
#' results zip is downloaded from `<service>/results/file?id=<key>`. This
#' interface is not documented by NRCan and may change; the service URL can
#' be changed with `options(geotreesgnss.csrs_url = ...)`, and the user
#' agent (by default the same as NRCan's script) with
#' `options(geotreesgnss.csrs_user_agent = ...)`. If submission fails after
#' the upload, CSRS-PPP may still process the file and email the results:
#' read those with [read_csrs_sum()] rather than resubmitting.
#'
#' You need a (free) CSRS-PPP account: pass its email address as `email`.
#' CSRS-PPP also emails the results to it.
#'
#' @section File size:
#' CSRS-PPP accepts files up to 300 MB. A larger file is zipped to a
#' temporary file for submission, which is deleted afterwards (kept in
#' `out_dir` with `intermediate = TRUE`); the original RINEX file is left
#' unchanged. If the zipped file is still too large, `csrs_ppp()`
#' stops: truncate the RINEX file (e.g. with `gfzrnx` or `teqc`) and submit
#' it again.
#'
#' @section Orbit products and heights:
#' CSRS-PPP uses the best orbit product available when the data are
#' processed: ultra-rapid about an hour after observation, rapid after about
#' a day, final after about two weeks. The product used is in the
#' `orbit_product` column, with a warning if it is not final; resubmit once
#' final products are available. The vertical datum and geoid model CSRS-PPP
#' used are in `vertical_datum` and `geoid_model`. Its geoid models cover
#' Canada only, so elsewhere `orthometric_height_m` is `NA`; see
#' [add_egm2008()].
#'
#' @param rinex Paths to RINEX observation files (`.yyO`, `.obs`, `.rnx`, or
#'   compressed: `.zip`, `.gz`, `.Z`), one submission each.
#' @param email Email address of your CSRS-PPP account.
#' @param out_dir Folder for the results. Each file's results are unzipped
#'   into a subfolder `<file>_csrs-ppp`, and the downloaded zip is then
#'   deleted (unless `intermediate = TRUE`, or if unzipping or reading the
#'   `.sum` fails). Defaults to the folder of each RINEX file.
#' @param vdatum Vertical datum for orthometric heights: `"cgvd2013"` or
#'   `"cgvd28"`.
#' @param max_mb Largest file CSRS-PPP accepts (MB).
#' @param wait_min Minutes to wait for each result before giving up.
#' @param poll_s Seconds between status checks.
#' @param output_pdf PDF report: `"lite"` or `"full"`.
#' @param lang Language of the results: `"en"` or `"fr"`.
#' @param intermediate Keep the intermediate zip files in `out_dir`: the
#'   results zip as downloaded (`<file>_csrs-ppp.zip`) and, for files over
#'   `max_mb`, the zipped RINEX file that was uploaded (`<file>.zip`). By
#'   default both are deleted once they are no longer needed.
#'
#' @return A data frame as from [read_csrs_sum()], one row per RINEX file,
#'   with four more columns: `rinex` (the input file), `csrs_key` (CSRS-PPP's
#'   submission key), `results_dir` (the unzipped results, including the
#'   `.pos` epoch-by-epoch solution and the PDF report) and `pos_file`.
#'
#' @examples
#' \dontrun{
#' base <- csrs_ppp("Reach_base_raw_20260101120000.26O", email = "me@example.org")
#' base[, c("lat_deg", "lon_deg", "ellipse_height_m", "orbit_product")]
#' }
#'
#' @seealso [read_csrs_sum()] to read results downloaded from the CSRS-PPP
#'   website.
#' @export
csrs_ppp <- function(rinex, email, out_dir = NULL, vdatum = c("cgvd2013", "cgvd28"),
    max_mb = 300, wait_min = 60, poll_s = 10, output_pdf = c("lite", "full"),
    lang = c("en", "fr"), intermediate = FALSE) {
  if (missing(email) || !is.character(email) || length(email) != 1 ||
      !grepl("^[^@[:space:]]+@[^@[:space:]]+\\.[^@[:space:]]+$", email)) {
    stop("`email` must be the email address of your CSRS-PPP account")
  }
  vdatum <- match.arg(vdatum)
  output_pdf <- match.arg(output_pdf)
  lang <- match.arg(lang)
  missing_files <- rinex[!file.exists(rinex)]
  if (length(missing_files)) {
    stop("RINEX file(s) not found: ", paste(missing_files, collapse = ", "))
  }

  res <- lapply(rinex, function(f) {
    dir <- if (is.null(out_dir)) dirname(f) else out_dir
    dir.create(dir, showWarnings = FALSE, recursive = TRUE)
    upload <- csrs_size_check(f, max_mb)
    # A temporary zip of an oversized file is removed afterwards (or kept in
    # `dir` with intermediate = TRUE); the original RINEX file is never touched
    if (!identical(upload, f)) {
      on.exit(unlink(dirname(upload), recursive = TRUE), add = TRUE)
      if (intermediate) csrs_keep(upload, dir)
    }

    message("Submitting ", basename(upload), " to CSRS-PPP (Static, ITRF)")
    key <- csrs_submit(upload, email, vdatum = vdatum, output_pdf = output_pdf,
      lang = lang)
    csrs_wait(key, basename(f), wait_min, poll_s)

    stem <- sub("\\.(zip|gz|Z)$", "", basename(f))
    zipfile <- file.path(dir, paste0(stem, "_csrs-ppp.zip"))
    csrs_download(key, zipfile)
    b <- csrs_read_results(zipfile, file.path(dir, paste0(stem, "_csrs-ppp")), f)
    # Results unzipped and read: the zip is no longer needed (it is kept if
    # anything above failed, or with intermediate = TRUE)
    if (!intermediate) unlink(zipfile)
    b$csrs_key <- key
    b[c(setdiff(names(b), c("rinex", "csrs_key", "results_dir", "pos_file")),
      "rinex", "csrs_key", "results_dir", "pos_file")]
  })
  do.call(rbind, res)
}


# Internal helpers -------------------------------------------------------------------

csrs_url <- function(path = "") {
  paste0(getOption("geotreesgnss.csrs_url",
    "https://webapp.csrs-scrs.nrcan-rncan.gc.ca/CSRS-PPP/service"), path)
}

# Send NRCan's csrs_ppp_auto.py user agent (change with
# options(geotreesgnss.csrs_user_agent = ...)). Accept anything: the service
# (Tomcat) answers HTTP 406 if its reply type is not in the Accept header, and
# the results endpoint returns a zip
csrs_request <- function(path) {
  req <- httr2::request(csrs_url(path))
  req <- httr2::req_user_agent(req, getOption("geotreesgnss.csrs_user_agent",
    "CSRS-PPP access via Python Browser Emulator"))
  req <- httr2::req_headers(req, Accept = "*/*")
  # Show the service's own message when it refuses a request
  req <- httr2::req_error(req, body = function(resp) {
    b <- tryCatch(httr2::resp_body_string(resp), error = function(e) "")
    b <- trimws(gsub("<[^>]+>", " ", b))
    b <- gsub("[[:space:]]+", " ", b)
    if (nzchar(b)) paste("CSRS-PPP replied:", substr(b, 1, 500))
  })
  httr2::req_retry(req, max_tries = 3)
}

# Submit one file; returns CSRS-PPP's key for the submission
csrs_submit <- function(file, email, vdatum = "cgvd2013", output_pdf = "lite",
    lang = "en") {
  req <- httr2::req_body_multipart(csrs_request("/submit"),
    return_email = email,
    cmd_process_type = "std",
    ppp_access = "nobrowser_status",
    language = lang,
    user_name = email,
    process_type = "Static",
    sysref = "ITRF",
    nad83_epoch = "CURR",
    v_datum = vdatum,
    output_pdf = output_pdf,
    rfile_upload = curl::form_file(file, type = "text/plain"))
  resp <- tryCatch(httr2::req_perform(httr2::req_timeout(req, 600)),
    httr2_http = function(e) {
      stop(conditionMessage(e), "\nThe file may have been uploaded anyway: if ",
        "CSRS-PPP emails results for ", basename(file), ", read the .sum with ",
        "read_csrs_sum() rather than resubmitting.", call. = FALSE)
    })
  key <- trimws(httr2::resp_body_string(resp))
  # A key is a single token; anything else is a refusal message
  if (!nzchar(key) || grepl("[[:space:]<]", key) ||
      tolower(key) %in% c("error", "processing", "done")) {
    stop("CSRS-PPP did not accept ", basename(file), ": ", substr(key, 1, 500))
  }
  key
}

csrs_status <- function(key) {
  req <- httr2::req_url_query(csrs_request("/results/status"), id = key)
  resp <- httr2::req_perform(httr2::req_timeout(req, 30))
  tolower(trimws(httr2::resp_body_string(resp)))
}

csrs_wait <- function(key, label, wait_min, poll_s) {
  deadline <- Sys.time() + wait_min * 60
  repeat {
    status <- csrs_status(key)
    if (grepl("done", status)) return(invisible(TRUE))
    if (grepl("error", status)) {
      stop("CSRS-PPP reported an error processing ", label, " (key ", key, ")")
    }
    if (Sys.time() > deadline) {
      stop("CSRS-PPP had not finished ", label, " after ", wait_min,
        " minutes (key ", key, ", status '", status, "'). The results will ",
        "also be emailed.")
    }
    Sys.sleep(poll_s)
  }
}

csrs_download <- function(key, zipfile) {
  req <- httr2::req_url_query(csrs_request("/results/file"), id = key)
  resp <- httr2::req_perform(httr2::req_timeout(req, 600))
  writeBin(httr2::resp_body_raw(resp), zipfile)
  invisible(zipfile)
}

# Unzip a results archive and read its .sum file
csrs_read_results <- function(zipfile, res_dir, rinex) {
  dir.create(res_dir, showWarnings = FALSE)
  files <- tryCatch(utils::unzip(zipfile, exdir = res_dir, junkpaths = TRUE),
    error = function(e) character(0), warning = function(w) character(0))
  if (length(files) == 0) {
    stop("CSRS-PPP results for ", basename(rinex), " are not a zip file: ",
      zipfile)
  }
  sum_file <- files[grepl("\\.sum$", files, ignore.case = TRUE)]
  if (length(sum_file) == 0) {
    err <- files[basename(files) == "errors.txt"]
    stop("No .sum file in CSRS-PPP results for ", basename(rinex),
      if (length(err)) paste0(":\n", paste(readLines(err, warn = FALSE), collapse = "\n")))
  }
  pos_file <- files[grepl("\\.pos$", files, ignore.case = TRUE)]

  b <- read_csrs_sum(sum_file[1])
  if (!identical(toupper(b$processing_mode), "STATIC")) {
    warning("CSRS-PPP processed ", basename(rinex), " in ", b$processing_mode,
      " mode, not STATIC")
  }
  if (!is.na(b$orbit_product) && b$orbit_product != "final") {
    warning(basename(rinex), " was processed with ", b$orbit_product,
      " orbits; resubmit once final orbits are available (about 2 weeks after ",
      "observation)")
  }
  b$rinex <- rinex
  b$results_dir <- normalizePath(res_dir)
  b$pos_file <- if (length(pos_file)) normalizePath(pos_file[1]) else NA_character_
  b
}

# Copy an intermediate file into dir without overwriting an existing file
csrs_keep <- function(file, dir) {
  dest <- file.path(dir, basename(file))
  if (file.exists(dest)) {
    warning(dest, " already exists; uploaded zip not kept")
    return(invisible(NA_character_))
  }
  file.copy(file, dest)
  invisible(dest)
}

# Zip a file larger than max_mb into a new temporary folder (so no existing
# file is overwritten); stop if it is still too large
csrs_size_check <- function(f, max_mb) {
  mb <- function(x) file.size(x) / 1024^2
  if (mb(f) <= max_mb) return(f)
  tmp <- tempfile("csrs_upload_")
  dir.create(tmp)
  zipfile <- file.path(tmp, paste0(basename(f), ".zip"))
  message(basename(f), " is ", round(mb(f)), " MB (limit ", max_mb,
    " MB); zipping it for upload")
  status <- utils::zip(zipfile, f, flags = "-j9Xq")
  if (status != 0 || !file.exists(zipfile)) stop("Could not zip ", f)
  if (mb(zipfile) > max_mb) {
    unlink(tmp, recursive = TRUE)
    stop(basename(f), " is ", round(mb(zipfile)), " MB even when zipped (limit ",
      max_mb, " MB). Truncate the RINEX file (e.g. with gfzrnx or teqc) ",
      "and submit it again.")
  }
  zipfile
}
