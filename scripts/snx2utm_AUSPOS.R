# Extract corrected local base-station coordinates from an AUSPOS .SNX (SINEX) file
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-03-26

# Packages
library(sf)

# Read SNX file
lines <- readLines("./APS260840.SNX")

# Find start and end of +SOLUTION/ESTIMATE section
start <- grep("^\\+SOLUTION/ESTIMATE", lines)
end   <- grep("^\\+SOLUTION/APRIORI", lines)
estimate_lines <- lines[(start+1):(end-1)]

# Filter lines for station, e.g. R000
station_lines <- grep("R000", estimate_lines, value = TRUE)

# Extract X, Y, Z from STAX, STAY, STAZ
xyz <- sapply(c("STAX","STAY","STAZ"), function(coord) {
  line <- grep(coord, station_lines, value = TRUE)
  as.numeric(strsplit(line, "\\s+")[[1]][10])
})
names(xyz) <- c("X","Y","Z")

# Extract uncertainty on each dimension
xyz_unc <- sapply(c("STAX","STAY","STAZ"), function(coord) {
  line <- grep(coord, station_lines, value = TRUE)
  # Column 7 is the estimated value
  as.numeric(strsplit(line, "\\s+")[[1]][11])
})
names(xyz_unc) <- c("X","Y","Z")

# Make sf point in EPSG:9988 (ITRF2020)
pt_ecef <- st_sfc(st_point(xyz), crs = 9988)

# Get UTM zone
pt_wgs84 <- st_transform(pt_ecef, crs = 4326)
pt_wgs84_coord <- st_coordinates(pt_wgs84)
zone <- (floor((pt_wgs84_coord[1] + 180) / 6) %% 60) + 1
hemisphere <- ifelse(pt_wgs84_coord[2] < 0, "S", "N")
base_code <- ifelse(pt_wgs84_coord[2] < 0, 32700, 32600)
pt_utm_epsg <- base_code + zone

# Convert to local UTM
pt_utm <- st_transform(pt_ecef, crs = pt_utm_epsg)

# Extract UTM coordinates
pt_utm_coord <- st_coordinates(pt_utm)

# Inspect
pt_utm_coord  # X = easting, Y = northing, Z = ellipsoidal height
xyz_unc  # Uncertainty, in m
