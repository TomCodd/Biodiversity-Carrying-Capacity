
# Checks if the output file exists, and if it doesn't, it runs the creation code
if(!file.exists("inter_data/survey_squares/SurvSq_GB.shp")){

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

  ## Cleaning up
  rm(GB_grid)
  rm(BTO_data)
  rm(BTO_data_grid_squares)  
  rm(Survey_squares_GB)  
}