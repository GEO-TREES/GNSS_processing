# GNSS_plot_location

Protocol and code for geo-locating GEO-TREES plots with GNSS.

- `protocol/`: the GEO-TREES Plot Geo-Location Protocol (`GEO-TREES_Plot_Geo-Location_Protocol.pdf`) and the draw.io sources of its figures (`protocol/drawio/`, exported with `drawio_export.sh`).
- `geotreesgnss/`: R package that implements the processing steps of the protocol: base-station positions (CSRS-PPP, AUSPOS or a nearby CORS), rover post-processing with RTKLIB, and survey point positions with reliability checks in the GEO-TREES GNSS point format. See `geotreesgnss/README.md`.

Install the package with:

```r
remotes::install_github("GEO-TREES/GNSS_plot_location", subdir = "geotreesgnss")
```

## To do

- Sam: add recommendations from time in the field to the protocol.
- Follow up with Alex Mandel about getting RTKLIB on NASA MAAP.
- Test longer acquisitions (more than 35 minutes) with Emlid units for rover and field base-station.
- Collect more points with a handheld GNSS unit at the El Charco plot.
