# geotreesgnss

R package for processing GNSS data for GEO-TREES plot geo-location.

- `pos2loc()`: one position per Emlid Studio (or RTKLIB) static "all solutions" `.pos` file, in the GEO-TREES GNSS point format, with diagnostics of solution quality. Flags each point as reliable or not from the scatter of its fixed epochs (`rover_reliable`). The default `method = "auto"` uses the median of the fixed epochs for reliable points and the final epoch otherwise; `method = "emlid"` reproduces Emlid Studio's "best solution" exactly.
- `plot_convergence()`, `plot_track()`, `plot_quality()`, `plot_diagnostics()`, `plot_sessions()`, `plot_grid_fit()`, `plot_site()`, `plot_compare()`: diagnostic plots of `pos2loc()` results.
- `read_csrs_sum()`, `read_auspos_snx()`: base-station coordinates from CSRS-PPP and AUSPOS results, in UTM with east/north/up uncertainties, plus the orbit product (final/rapid/ultra-rapid), vertical datum and geoid model CSRS-PPP used.
- `add_egm2008()` (optional): orthometric heights above the EGM2008 geoid for base stations outside Canada, where CSRS-PPP gives none. Needs PROJ's `us_nga_egm08_25.tif` grid ([download](https://cdn.proj.org/us_nga_egm08_25.tif)).
- `csrs_ppp()`: submit base-station RINEX files to NRCan CSRS-PPP (static, ITRF) directly from R, and read the results.
- `rtk_static()`: post-process rover RINEX against the base station (static PPK) with RTKLIB's `rnx2rtkp`, using the CSRS-PPP base position, replacing Emlid Studio's static processing. Writes `.pos` files for `pos2loc()`.
- `cors_static()`, `cors_position()`, `pos_base_position()`: position the field base station from a nearby CORS (static baseline with RTKLIB-EX), as an alternative to CSRS-PPP when a CORS is within about 10–30 km.

## Workflow

Each step can be done in R or with the usual tools, and the outputs dropped
into the next step:

| Step | In R | Or outside R |
|---|---|---|
| 1. Base position | `csrs_ppp()`, or `cors_static()` + `pos_base_position()` with a nearby CORS | CSRS-PPP website; read the `.sum` with `read_csrs_sum()` |
| 2. Rover post-processing (PPK) | `rtk_static()` | Emlid Studio static processing, "All solutions" output |
| 3. Point positions | `pos2loc()`; check `rover_reliable` | |
| 4. Unreliable points | Keep them flagged (`rover_reliable`); re-survey, exclude or down-weight them | |

Under forest canopy many points have no reliable fixed solution. Their
reported uncertainty (a few cm) is the processing engine's formal estimate,
which assumes the fix is right; different engines can put the same point
metres apart. `pos2loc()` judges reliability from the scatter of the fixed
epochs instead (by default at least 25% of epochs fixed, with lateral and
vertical standard deviations of at most 5 cm). See the Reliability section of
`?pos2loc`.

When `.pos` files come from Emlid Studio, give `pos2loc()` the corresponding base file, so the output records its source and reference frame and checks it was entered correctly (unrounded):

```r
base <- read_csrs_sum("Reach_base_raw_20261119211819.sum")
res <- pos2loc(emlid_pos_files, base_position = base)
```

`rtk_static()` (RTKLIB-EX) agrees with Emlid Studio to about 1 cm where
there is a reliable fix. Under forest canopy, without a reliable fix, the two
(and different settings of either) can differ by decimetres to metres, and
none of the solutions is more trustworthy than the others. Keep those points
flagged as unreliable, and re-survey them, exclude them or give them less
weight when fitting the plot polygon.

### Base station from a nearby CORS

```r
cors <- cors_position("ABCD", x = ..., y = ..., z = ..., frame = "ITRF2020",
  epoch = 2020.0, ve = ..., vn = ..., vu = ...)   # published coordinates
pos <- cors_static("base/Reach_base_raw_20260101120000.26O", "cors/ABCD0850.26o", cors,
  nav = "cors/ABCD0850.26p")
base <- pos_base_position(pos)
rtk_static(rover, "base/Reach_base_raw_20260101120000.26O", base_position = base,
  nav = "base/Reach_base_raw_20260101120000.26P")
```

Use the CORS's published coordinates with their reference epoch and
velocity, not the approximate position in its RINEX header. Beyond about
10 km `cors_static()` switches to long-baseline settings; beyond 20–30 km
CSRS-PPP of the field base is usually as good or better.

## Installation

```r
# install.packages("remotes")
remotes::install_github("GEO-TREES/GNSS_plot_location", subdir = "geotreesgnss")
```

## Example

```r
library(geotreesgnss)

# Emlid Studio all-solutions .pos files
files <- list.files("rover", "\\.pos$", recursive = TRUE, full.names = TRUE)
files <- files[basename(dirname(files)) == "all_solutions" & !grepl("_events", files)]

res <- pos2loc(files)              # fixed median for reliable points
res                                # compact summary, with reliability
res$summary[, c("file_id", "rover_reliable", "rover_reliability")]
pos2loc(files, method = "emlid")   # identical to Emlid Studio's best solution
plot_quality(res)                  # which points need attention?
plot_sessions(res, base = "base.sum")  # did every rover session fall inside a base log?
plot_convergence(res, 2)           # how did point 2's solution converge?

# Last fix (or float) held for at least 2 minutes
res_stable <- pos2loc(files, method = "stable", min_run_s = 120)
plot_compare(res, res_stable)

write.csv(res$summary, "gnss_points.csv", row.names = FALSE)

# Base station from CSRS-PPP results downloaded from the website
base <- read_csrs_sum("Reach_base_raw_20260101120000.sum")

# ...or submitted from R (static mode, ITRF)
base <- csrs_ppp("Reach_base_raw_20260101120000.26O", email = "me@example.org")
base[, c("easting_utm_m", "northing_utm_m", "orbit_product", "geoid_model")]
```

### Submitting to CSRS-PPP

`csrs_ppp()` uses the same web interface as NRCan's `csrs_ppp_auto.py` batch
script, implemented in R with httr2 (no Python needed). You need a free
[CSRS-PPP](https://webapp.csrs-scrs.nrcan-rncan.gc.ca/geod/tools-outils/ppp.php)
account; pass its email address as `email`. Files over 300 MB are zipped
before submission; if still too large, `csrs_ppp()` stops and the file must
be truncated. Solutions processed with rapid or ultra-rapid orbits give a
warning: resubmit once final orbits are out, about two weeks after
observation.

### Processing rover files without Emlid Studio

`rtk_static()` runs RTKLIB's `rnx2rtkp` (from rtklibexplorer's
[RTKLIB-EX](https://github.com/rtklibexplorer/RTKLIB), BSD 2-clause) with
settings matching Emlid Studio's static processing: static mode, forward
filter, L1+L2+L5, 15° elevation mask, 35 dBHz SNR mask, GPS + SBAS + GLONASS +
Galileo + QZSS + BeiDou, fix-and-hold ambiguity resolution, all solutions.
Antenna heights come from the RINEX headers, plus the Reach RS4 L1
phase-centre offset (0.095 m), as Emlid Studio applies it.

```r
base <- read_csrs_sum("base/Reach_base_raw_20261119.sum")
rover <- list.files("rover", "\\.[0-9]{2}O$", recursive = TRUE, full.names = TRUE)
pos <- rtk_static(rover, base = "base/Reach_base_raw_20261119.26O", base_position = base,
  nav = "base/Reach_base_raw_20261119.26P")
res <- pos2loc(pos)
```

`.pos` files go in an `rtklib/` folder next to each rover file, with the
RTKLIB configuration used (`.conf`). `rnx2rtkp` is bundled: its C source is in
`src/rtklib/` and is compiled when the package is installed, so no separate
RTKLIB installation is needed. Installing from source needs a C compiler:
on macOS the Xcode command-line tools (`xcode-select --install`), on Windows
[Rtools](https://cran.r-project.org/bin/windows/Rtools/). The bundled code is
RTKLIB-EX 2.5.1 (BSD 2-clause); see `inst/COPYRIGHTS`.

See `?pos2loc` for the methods and output columns, and
`system.file("extdata", "pt_cols.csv", package = "geotreesgnss")` for the
GEO-TREES GNSS point format.

A command-line wrapper is in
`system.file("scripts", "pos2loc_cli.R", package = "geotreesgnss")`:

```sh
Rscript pos2loc_cli.R point_a.pos point_b.pos --method stable --out points.csv
```

## Example data

`inst/extdata/` contains:

- `example_site/`: synthetic Emlid Studio style outputs (all and best
  solutions) for four invented survey points, used in examples and tests.
- `example_short.pos`: a short, mostly fixed synthetic solution.
- `example_base.sum`: a synthetic CSRS-PPP summary file.
- `rtklib_sample/`: RTKLIB's sample rover and base RINEX files (2005), used to
  test the bundled `rnx2rtkp`.
- `pt_cols.csv`: the GEO-TREES GNSS point format.

The synthetic files are written by `data-raw/make_extdata.R`. Their positions
are invented (a site in the Atlantic Ocean), so none describes a real plot.
