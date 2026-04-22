# Summarise solutions from a .pos file produced by Emlid Studio to single location estimate
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-04-22

# Packages
library(ggplot2)
library(sf)
library(scales)

# Import .pos file for a single survey point
x <- read.table("../data/Reach_raw_20260325190329_BCI-base.pos", header = TRUE, skip = 9)

# Re-code quality flags
x$Q_fac <- factor(x$Q, 
  levels = 1:6, 
  labels = c("fix", "float", "sbas", "dgps", "single", "ppp"))

# Convert to local UTM
zone <- (floor((mean(x$longitude.deg.) + 180) / 6) %% 60) + 1
hemisphere <- ifelse(mean(x$latitude.deg.) < 0, "S", "N") 
base_utm <- ifelse(mean(x$latitude.deg.) < 0, 32700, 32600)
utm_epsg <- base_utm + zone

x_sf <- st_as_sf(x, coords = c("longitude.deg.", "latitude.deg."), crs = 4326)
x_utm <- st_transform(x_sf, utm_epsg) 

x <- cbind(x, st_coordinates(x_utm))

# Visually inspect distribution of solutions
ggplot() +
  geom_sf(data = x_utm, aes(colour = Q_fac)) +
  coord_sf(datum = st_crs(utm_epsg)) + 
  scale_x_continuous(labels = label_comma(accuracy = 0.01)) + 
  scale_y_continuous(labels = label_comma(accuracy = 0.01)) + 
  labs(
    x = "Easting (m)",
    y = "Northing (m)",
    colour = "Solution type") + 
  theme_bw() + 
  theme(legend.position = "bottom")

# Filter data (optional)
# E.g. restrict to 'Fixed' (Q=1) or 'Float' (Q=2) solutions
# x <- x[x$Q %in% c(1, 2),]

# Calculate mean position
lon_mean <- mean(x$longitude.deg., na.rm = TRUE)
lat_mean <- mean(x$latitude.deg, na.rm = TRUE)

# Calculate mean position
X_mean <- mean(x$X, na.rm = TRUE)
Y_mean <- mean(x$Y, na.rm = TRUE)
Z_mean <- mean(x$height.m., na.rm = TRUE)

# Calculate uncertainty 
# Root Mean Square Error (RMSE) of receiver errors
sdn_rmse <- sqrt(mean(x$sdn.m.^2, na.rm = TRUE))
sde_rmse <- sqrt(mean(x$sde.m.^2, na.rm = TRUE))
sdu_rmse <- sqrt(mean(x$sdu.m.^2, na.rm = TRUE))

# Horizontal uncertainty (Distance Root Mean Square Error - DRMSE)
drmse <- sqrt(sdn_rmse^2 + sde_rmse^2)

# Print results 
cat("\n--- UTM coordinates ---\n")
cat(sprintf("UTM zone: %s%s (EPSG:%s)\n", zone, hemisphere, utm_epsg))
cat(sprintf("Easting: %.3f m\n", X_mean))
cat(sprintf("Northing: %.3f m\n", Y_mean))
cat(sprintf("Elevation: %.3f m\n", Z_mean))
cat("\n--- Uncertainty ---\n")
cat(sprintf("Northing (RMSE): %.4f m\n", sdn_rmse))
cat(sprintf("Easting (RMSE): %.4f m\n", sde_rmse))
cat(sprintf("Elevation (RMSE): %.4f m\n", sdu_rmse))
cat(sprintf("Horizontal (DRMSE): %.4f m\n", drmse))
cat("\n--- Lat-long coordinates ---\n")
cat(sprintf("Longitude: %.5f degrees\n", lon_mean))
cat(sprintf("Latitude: %.5f degrees\n", lat_mean))
