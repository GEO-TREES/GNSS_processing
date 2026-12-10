#!/usr/bin/env Rscript
# Command-line interface to geotreesgnss::pos2loc()
#
# Usage:
#   Rscript pos2loc_cli.R <file.pos> [more .pos files ...] [options]
#
# Options:
#   --method <m>       auto (default), fixed_median, emlid, last_q, stable or mean.
#   --quality <list>   Comma-separated solution types for last_q, stable and
#                      mean, from fix,float,sbas,dgps,single,ppp. Default: fix,float.
#   --min-run <s>      Minimum continuous run (seconds) for stable. Default: 120.
#   --window <min>     For mean, only average the last <min> minutes.
#   --settle <min>     Window (minutes) for the settling diagnostic. Default: 10.
#   --reliable-sd <m>  Largest fixed-epoch SD (m) for a reliable point. Default: 0.05.
#   --reliable-fix <%> Smallest % of fixed epochs for a reliable point. Default: 25.
#   --epsg <code>      Force a projected CRS.
#   --out <file.csv>   Write the summary table to a CSV file.
#
# Find this script with: system.file("scripts", "pos2loc_cli.R", package = "geotreesgnss")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0 || any(args %in% c("-h", "--help"))) {
  cat("Usage: Rscript pos2loc_cli.R <file.pos> [...] [--method auto|fixed_median|emlid|last_q|stable|mean]",
    "[--quality fix,float,...] [--min-run s] [--window min] [--settle min]",
    "[--reliable-sd m] [--reliable-fix pct] [--epsg code] [--out file.csv]\n\n",
    "Reproduces Emlid Studio's best solution exactly with --method emlid,\n",
    "--method last_q --quality fix, or --method stable --min-run 0.\n",
    "See ?geotreesgnss::pos2loc for details.\n")
  quit(status = if (length(args) == 0) 1 else 0)
}

flag_vals <- c("--method", "--quality", "--min-run", "--window", "--settle",
  "--epsg", "--out", "--reliable-sd", "--reliable-fix")
get_opt <- function(flag, default = NULL) {
  i <- match(flag, args)
  if (is.na(i)) return(default)
  if (i == length(args)) stop(flag, " needs a value")
  args[i + 1]
}
num_opt <- function(flag, default = NULL) {
  v <- get_opt(flag)
  if (is.null(v)) default else as.numeric(v)
}
drop <- which(args %in% flag_vals)
drop <- c(drop, drop + 1)
paths <- if (length(drop)) args[-drop] else args

res <- geotreesgnss::pos2loc(
  paths,
  method = get_opt("--method", "auto"),
  quality = strsplit(get_opt("--quality", "fix,float"), ",")[[1]],
  min_run_s = num_opt("--min-run", 120),
  window_min = num_opt("--window"),
  settle_min = num_opt("--settle", 10),
  epsg = num_opt("--epsg"),
  reliable_sd_m = num_opt("--reliable-sd", 0.05),
  reliable_fix_pct = num_opt("--reliable-fix", 25)
)
print(res)

out <- get_opt("--out")
if (!is.null(out)) {
  utils::write.csv(res$summary, out, row.names = FALSE)
  message("Wrote ", out)
}
