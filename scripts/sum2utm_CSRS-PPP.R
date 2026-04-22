# Extract corrected local base-station coordinates from a CSRS-PPP .sum file
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-04-22

# Packages
library(sf)

# Read SNX file
lines <- readLines("../data/Reach_raw_20260324153808.sum")

# Find lines to extract
lines_xyz <- grep("^POS\\s+[XYZ]", lines, value = TRUE)
header_xyz <- grep("^POS CRD", lines, value = TRUE)
header_new <- strsplit(gsub("CORRELATIONS", "CORR_1 CORR_2 CORR_3", header_xyz), "\\s+")[[1]]

lines_proj <- grep("^PRJ", lines, value = TRUE)

# Convert coordinates to dataframe
xyz_df <- read.table(textConnection(lines_xyz), 
  fill = TRUE, col.names = header_new)

# Extract projection to dataframe
proj_df <- read.table(textConnection(lines_proj[2]),
  fill = TRUE, col.names = strsplit(lines_proj[1], "\\s+")[[1]])

# Check CRS is a UTM
stopifnot(proj_df$TYPE == "UTM")

# Extract UTM zone and convert to EPSG code
epsg_base <- ifelse(proj_df$HEMISPHERE == "N", 32600, 32700)
epsg_add <- proj_df$ZONE
epsg <- epsg_base + epsg_add

# Extract X, Y, and Z coordinates
X <- xyz_df$ESTIMATED[xyz_df$CRD == "X"]
Y <- xyz_df$ESTIMATED[xyz_df$CRD == "Y"]
Z <- xyz_df$ESTIMATED[xyz_df$CRD == "Z"]

# Extract uncertainty on X, Y, and Z coordinates
X_unc <- xyz_df$SIGMA.95..[xyz_df$CRD == "X"]
Y_unc <- xyz_df$SIGMA.95..[xyz_df$CRD == "Y"]
Z_unc <- xyz_df$SIGMA.95..[xyz_df$CRD == "Z"]

# Make sf point in EPSG:9988 (ITRF2020)
pt_st <- st_point(c(X, Y, Z))
pt_sf <- st_sfc(pt_st, crs = st_crs(9988))

# Reproject to local UTM
pt_utm <- st_transform(pt_sf, crs = epsg)

# Reproject to WGS84
pt_wgs84 <- st_transform(pt_sf, crs = 4326)

# Extract UTM coordinates
pt_utm_coord <- st_coordinates(pt_utm)
pt_wgs84_coord <- st_coordinates(pt_wgs84)

# Inspect
cat("\n--- UTM coordinates ---\n")
cat(sprintf("UTM zone: %s%s (EPSG:%s)\n", proj_df$ZONE, proj_df$HEMISPHERE, epsg))
cat(sprintf("Easting: %.3f m\n", pt_utm_coord[,"Y"]))
cat(sprintf("Northing: %.3f m\n", pt_utm_coord[,"X"]))
cat(sprintf("Elevation: %.3f m\n", pt_utm_coord[,"Z"]))
cat("\n--- Uncertainty ---\n")
cat("Standard deviation (95%) (m) of PPP estimated coordinates\n")
cat(sprintf("Easting Uncertainty: %.4f m\n", X_unc))
cat(sprintf("Northing Uncertainty: %.4f m\n", Y_unc))
cat(sprintf("Elevation Uncertainty: %.4f m\n", Z_unc))
cat("\n--- Lat-long coordinates ---\n")
cat(sprintf("Longitude: %.5f m\n", pt_wgs84_coord[,"X"]))
cat(sprintf("Latitude: %.5f m\n", pt_wgs84_coord[,"Y"]))
