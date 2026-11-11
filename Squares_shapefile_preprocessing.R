message("Starting survey square pre-processing")

# Checks if the output files exist, and if they don't, the code to create them is run
if(!file.exists("inter_data/survey_squares/SurvSq_GB_250m.shp") ||
  !file.exists("inter_data/survey_squares/SurvSq_GB_500m.shp")){
  
  message("buffered shapefile not found in 'inter_data/survey_squares' - generating now")

  library(sf)

  ##  Data reading
  BTO_data <- read.csv("data/BTO_BBS_bird_dataset.csv") # Reads in Breeding Bird data
  GB_grid <- read_sf("data/OS_Grid/gb-grids_6517532/1km_grid_region.shp") # Reads in OS Grid data

  ##  Data checks
  BTO_data_grid_squares <- unique(BTO_data$square) # Creates list of the squares used in BBS

  ## Data Selection 
  # Subset the grid squares to include only the relevant ones
  Survey_squares_GB <- GB_grid[GB_grid$PLAN_NO %in% BTO_data_grid_squares, ]

  # Saves the relevant squares as their own shapefile
  write_sf(Survey_squares_GB, "inter_data/survey_squares/SurvSq_GB.shp")

  # The American surveys used buffered routes. This square is essentially 2x1km routes buffered by 
  # 250m already, aside from at the starts and ends. For most of the route, a 250 buffer will be 
  # similar to the American 500m buffer.

  # Buffering to the equivalent of the american 500m buffer (mostly)
  buffer_250m <- st_buffer(Survey_squares_GB, 250)
  write_sf(buffer_250m, "inter_data/survey_squares/SurvSq_GB_250m.shp")

  # Buffering to the equivalent of a 750m buffer (Or a 500m buffer minimum)
  buffer_500m <- st_buffer(Survey_squares_GB, 500)
  write_sf(buffer_500m, "inter_data/survey_squares/SurvSq_GB_500m.shp")

  message("buffered shapefiles generated")

  ## Cleaning up
  rm(GB_grid)
  rm(BTO_data)
  rm(BTO_data_grid_squares)
  rm(Survey_squares_GB) 
  rm(buffer_250m)
  rm(buffer_500m)
} else {
  message("Buffered shapefiles already present - process complete")
}