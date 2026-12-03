
# Package import ----
library(terra)

# Data import & Processing ----

message("Starting Meteorology pre-processing")

# First, creates a list of the .nc files present.
file_list <- list.files(here::here("data", "Meteorology"), pattern = "^[a-zA-Z0-9_-]*.nc")

message("Checking meteorology data .nc files")

for(i in 1:length(file_list)){

  # Then, extracts the year (removes repeating part ofthe file name, then extracts first 4 characters
  # NOTE: Will only work on the names that the files were downloaded as - e.g. tas_hadukgrid_uk_1km_mon_200001-200012.nc
  year <- substr(sub("tas_hadukgrid_uk_1km_mon_", "", file_list[i]), 1, 4)

  file_name <- paste0(year, "_mean_monthly_temp.tif")

  # Wrap it in an if statement for repeatability - doesn't run if the data already exists 
  if(!file.exists(here::here("inter_data", "Meteorology", file_name))){

    message(paste0("Processing meteorology data from ", year))

    # Extracts the data
    weather_brick_terra <- rast(here::here("data", "Meteorology", file_list[i]))

    # Makes sure its in the right projection
    crs(weather_brick_terra)  <- "epsg:27700"

    # Optional - plots it
    #plot(weather_brick)

    # Writes to a tif
    terra::writeRaster(weather_brick_terra, here::here("inter_data", "Meteorology", file_name))

    rm(weather_brick_terra)

    message(paste0("Meteorology data from ", year, " saved in inter_data/Meteorology"))

  } else {
    message(paste0("Meteorology data from ", year, " already processed - skipping"))
  }
}

rm(list = c("file_list", "file_name", "i", "year"))