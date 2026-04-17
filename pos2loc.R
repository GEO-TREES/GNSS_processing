# Summarise solutions from a .pos file to single location estimate
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-04-17

# Import .pos file for a single survey point
x <- read.table("x.pos", header = TRUE, skip = 9)

# Filter data (optional)
# E.g. restrict to 'Fixed' (Q=1) or 'Float' (Q=2) solutions
# x <- x[x$Q %in% c(1, 2),]

# Calculate mean position
lat_mean <- mean(x$latitude.deg, na.rm = TRUE)
lon_mean <- mean(x$longitude.deg., na.rm = TRUE)
height_mean <- mean(x$height.m., na.rm = TRUE)

# Calculate uncertainty 
# Root Mean Square Error (RMSE) of receiver errors
sdn_rmse <- sqrt(mean(x$sdn.m.^2, na.rm = TRUE))
sde_rmse <- sqrt(mean(x$sde.m.^2, na.rm = TRUE))
sdu_rmse <- sqrt(mean(x$sdu.m.^2, na.rm = TRUE))

# Horizontal uncertainty (Distance Root Mean Square Error - DRMSE)
drmse <- sqrt(sdn_rmse^2 + sde_rmse^2)

# Print results 
cat("--- Summarized point ---\n")
cat(sprintf("Latitude: %.9f degrees\n", lat_mean))
cat(sprintf("Longitude: %.9f degrees\n", lon_mean))
cat(sprintf("Height: %.4f meters\n", height_mean))

cat("\n--- Uncertainty (receiver estimated) ---\n")
cat(sprintf("Northing Unc. (RMSE): %.4f m\n", sdn_rmse))
cat(sprintf("Easting Unc. (RMSE): %.4f m\n", sde_rmse))
cat(sprintf("Vertical Unc. (RMSE): %.4f m\n", sdu_rmse))
cat(sprintf("Horizontal Unc. (DRMSE): %.4f m\n", drmse))
