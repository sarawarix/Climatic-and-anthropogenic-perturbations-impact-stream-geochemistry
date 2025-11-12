library(terra)
library(dplyr)
library(rkt)

points <- data.frame(lon = camels_topo$gauge_lon, lat = camels_topo$gauge_lat)
base_dir <- "/Users/u1322101/Library/CloudStorage/OneDrive-UniversityofUtah/Documents_OneDrive/Mines/LT_CQ_data/R_LTCQ/Precip_ET_products/PRISM_round2"
subfolders <- list.dirs(base_dir, full.names = TRUE, recursive = FALSE)

points_vect <- vect(points, geom = c("lon", "lat"), crs = "EPSG:4326")

precip_data_list <- vector("list", nrow(points))

for (i in 1:nrow(points)) {
  precip_data_list[[i]] <- data.frame(Date = as.Date(character()), Precipitation = numeric())
}


for (year_folder in subfolders) {
    raster_files <- list.files(path = year_folder, pattern = "\\.bil$", full.names = TRUE)
  
  for (raster_file in raster_files) {
    
    # Extract the date from the filename (assuming format 'PRISM_ppt_stable_4kmD2_yyyymmdd_bil.bil')
    file_name <- basename(raster_file)
    date_str <- substr(file_name, 24, 31)  # Extract yyyyMMdd
    date <- as.Date(date_str, format = "%Y%m%d")
    
    # Load the raster file
    r <- tryCatch({
      rast(raster_file)
    }, error = function(e) {
      warning(paste("Failed to load raster:", raster_file, "Error:", e$message))
      return(NULL)
    })
    
    # Skip if raster failed to load
    if (is.null(r)) next 
    
    # Reproject the points to match the raster CRS if needed
    if (crs(r) != crs(points_vect)) {points_vect <- project(points_vect, crs(r))}
    
    # Extract precipitation values at watershed locations
    precip_values <- tryCatch({extract(r, points_vect)[,2]},  # Extract only the precipitation column
     error = function(e) {warning(paste("Extract failed for raster:", raster_file, "Error:", e$message))
      return(rep(NA, nrow(points)))})  # Return NAs to avoid breaking loop
    
    for (i in 1:nrow(points)) {precip_data_list[[i]] <- rbind(precip_data_list[[i]], data.frame(Date = date, Precipitation = precip_values[i]))}}}



############et download
####downlaod SSEBOP

# Load required libraries
library(terra)
library(sf)
library(dplyr)

et_dir <- "/Users/u1322101/Library/CloudStorage/OneDrive-UniversityofUtah/Documents_OneDrive/Mines/LT_CQ_data/R_LTCQ/Precip_ET_products/ET_rasters"
et_files <- list.files(et_dir, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)
camels_sf <- st_as_sf(camels_topo, coords = c("gauge_lon", "gauge_lat"), crs = 4326)
camels_vect <- vect(camels_sf)

et_final <- vector("list", length = nrow(camels_topo))
names(et_final) <- camels_topo$gauge_id  

for (file in et_files) {
  
  date_str <- gsub("det([0-9]{7})\\.modisSSEBopETactual\\.tif$", "\\1", basename(file))
    year <- as.numeric(substr(date_str, 1, 4))
  doy <- as.numeric(substr(date_str, 5, 7))
  
  date <- as.Date(doy - 1, origin = paste0(year, "-01-01"))
  
  et_raster <- tryCatch({
    rast(file)
  }, error = function(e) {
    message(paste("Skipping file:", file, " - not recognized as valid raster."))
    return(NULL) })
  
  if (is.null(et_raster)) next
  
  if (!identical(crs(et_raster), crs(camels_vect))) {
    camels_vect <- project(camels_vect, crs(et_raster)) 
  }
  
  et_values <- tryCatch({
    terra::extract(et_raster, camels_vect, method = "bilinear")  
  }, error = function(e) {
    message(paste("Skipping extraction for:", file, " - extraction failed."))
    return(NULL)
  })
  
  if (is.null(et_values)) next
  
  for (i in seq_along(et_final)) {
    if (is.null(et_final[[i]])) {
      et_final[[i]] <- data.frame(Date = date, ET_mm = et_values[i,2])
    } else {et_final[[i]] <- bind_rows(et_final[[i]], data.frame(Date = date, ET_mm = et_values[i,2]))}}}

######################


pet <- vector("list", length(et_final))

for (i in seq_along(et_final)) {
  merged_df <- merge(et_final[[i]], precip_data_list[[i]], by = "Date", all = TRUE)
  colnames(merged_df) <- c("Date", "ET_mm", "Precipitation")
  merged_df$ET_mm_1000 <- merged_df$ET_mm / 1000
  merged_df$P_ET <- pmax(merged_df$Precipitation - merged_df$ET_mm_1000, 0) 
  pet[[i]] <- merged_df}




seasonal_mann_kendall <- function(df) {
  df$Date <- as.Date(df$Date)
  
  df$year_numeric <- as.numeric(format(df$Date, "%Y")) +
    as.numeric(format(df$Date, "%j")) / 365.25
    df$season <- as.numeric(format(df$Date, "%m"))
  
  if (!("P_ET" %in% colnames(df)) || all(is.na(df$P_ET))) { return(NA) }
  
  smk_result <- rkt::rkt(date = df$year_numeric, y = df$P_ET, block = df$season, rep = "a", correct = TRUE)
    return(smk_result)}

smk_pet <- lapply(pet, seasonal_mann_kendall)
pet_tau <- sapply(smk_pet, function(x) if (is.list(x) && !is.null(x$tau)) x$tau else NA)
tau_2000_matrix$pet_tau <- pet_tau



