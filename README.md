# GNSS_plot_location

Protocol and code for geo-locating GEO-TREES plots with GNSS.

- `protocol/`: the GEO-TREES Plot Geo-Location Protocol (`GEO-TREES_Plot_Geo-Location_Protocol.pdf`) and the draw.io sources of its figures (`protocol/drawio/`, exported with `drawio_export.sh`).
- `geotreesgnss/`: R package that implements the processing steps of the protocol: base-station positions (CSRS-PPP, AUSPOS or a nearby CORS), rover post-processing with RTKLIB, and survey point positions with reliability checks in the GEO-TREES GNSS point format. See `geotreesgnss/README.md`.
- `archive/sam_panama/`: Sam Grubinger's 2026 analysis of the Panama test data (`GNSS_Panama_example.qmd`, its rendered `.html` as on `main`; the `solutions_Panama_example.csv` it writes is not tracked, and is kept on Google Drive). Kept for reference; it predates the package.
- `archive/john_panama/`: John Godlee's rewrite of the same analysis (`GNSS_Panama_example.qmd`, rendered with `compile.sh` to `GNSS_Panama_example.html`). It reads the site data from `../sites/Panama`, outside the repository.

Install the package with:

```r
remotes::install_github("GEO-TREES/GNSS_plot_location", subdir = "geotreesgnss")
```

## To do

- Sam: add recommendations from time in the field to the protocol.
- Follow up with Alex Mandel about getting RTKLIB on NASA MAAP.
- Test longer acquisitions (more than 35 minutes) with Emlid units for rover and field base-station.
- Collect more points with a handheld GNSS unit at the El Charco plot.
