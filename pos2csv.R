# Extract corrected coordinates from multiple .pos files exported from Emlid Studio
# John L. Godlee (johngodlee@gmail.com)
# Last updated: 2026-03-26

# List files
# E.g. pos_files <- list.files(".", ".pos$", recursive = TRUE, full.names = TRUE)
# pos_files <- pos_files[!grepl("_events", pos_files) & grepl("ElCharco", pos_files)]

# Read files
pos_df_list <- lapply(pos_files, function(x) { 
  read.table(x, header = TRUE, skip = 9)
})
names(pos_df_list) <- pos_files

# Combine files
pos_df_all <- do.call(rbind, lapply(names(pos_df_list), function(x) { 
  file <- basename(x)
  # strs <- strsplit(gsub("\\.\\/ElCharco_", "", gsub("\\/Reach.*", "", x)), "_")[[1]]
  pos_df_list[[x]]$file <- file
  # pos_df_list[[x]]$point_id <- strs[1]
  # pos_df_list[[x]]$len <- gsub("min", "", strs[2])
  # pos_df_list[[x]]$type <- strs[4]
  pos_df_list[[x]]
}))

# Write files
write.csv(pos_df_all, "./pos_all.csv", row.names = FALSE)

# Column Name - Description
# X. - row index or observation sequence number
# GPST - date and time in GPS Time 
# latitude.deg. - geodetic latitude in decimal degrees
# longitude.deg. - geodetic longitude in decimal degrees
# height.m. - ellipsoidal height of the antenna in meters
# Q - quality flag (e.g. 1: Fix, 2: Float, 5: Single, 0: No solution)
# ns - number of satellites used in the position calculation
# sdn.m. - estimated standard deviation of the latitude (north) error
# sde.m. - estimated standard deviation of the longitude (east) error
# sdu.m. - estimated standard deviation of the elevation error
# sdne.m. - estimated covariance between the north and east components
# sdeu.m. - estimated covariance between the east and up components
# sdun.m. - estimated covariance between the up and north components
# age.s. - age of differential corrections (latency between base and rover)
# ratio - validation ratio for ambiguity resolution (higher indicates a more reliable "Fix")
# file - source .pos filename 
