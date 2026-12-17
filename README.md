# Workflow for processing GEO-TREES plot geo-location data

Protocol and code for geo-locating GEO-TREES plots with GNSS.

- `protocol/`: the GEO-TREES Plot Geo-Location Protocol (`GEO-TREES_Plot_Geo-Location_Protocol.pdf`) and draw.io sources for figures (`protocol/drawio/`, exported with `drawio_export.sh`).
- `geotreesgnss/`: R package that implements the processing steps of the protocol: base-station positions (CSRS-PPP, AUSPOS or a nearby CORS), rover post-processing with RTKLIB, and survey point positions with reliability checks in the GEO-TREES GNSS point format. See `geotreesgnss/README.md`.
- `archive/`: old exploratory analyses. See `archive/README.md`.

Install the R package with:

```r
remotes::install_github("GEO-TREES/GNSS_plot_location", subdir = "geotreesgnss")
```

