message("Starting survey square pre-processing")

# Filter Settings ----
# Sets the buffer size to 500, unless a different buffer size has already been set by the Main Script

if(!exists("Buffer_size")){
  Buffer_size <- 500
}

file_name <- paste0("SurvSq_GB_", Buffer_size, "m.shp")

# Checks if the output files exist, and if they don't, the code to create them is run
if(!file.exists(here::here("inter_data", "survey_squares", file_name))){
  
  message(paste0("buffered shapefile (", Buffer_size, "m) not found in 'inter_data/survey_squares' - generating now"))

  library(sf)
  library(tibble)

  ##  Data reading
  BTO_survey_data <- read.csv(here::here("data", "BTO_BBS", "BBS_visit_dataset.csv")) # Reads in Breeding Bird visit data
  GB_grid <- read_sf(here::here("data", "OS_Grid", "gb-grids_6517532", "1km_grid_region.shp")) # Reads in OS Grid data

  ##  Data checks
  BTO_data_grid_squares <- unique(BTO_survey_data$square) # Creates list of the squares used in BBS
  
  # The Scilly Isle surveys - we don't have land cover mapping for them, so we have to drop
  Scilly_squares <- c("SV9211", "SV8708")

  BTO_data_grid_squares <- BTO_data_grid_squares[BTO_data_grid_squares != Scilly_squares]


  ## Data Selection 
  # Subset the grid squares to include only the relevant ones
  Survey_squares_GB <- GB_grid[GB_grid$PLAN_NO %in% BTO_data_grid_squares, ]

  # Saves the relevant squares as their own shapefile
  write_sf(Survey_squares_GB, here::here("inter_data", "survey_squares", "SurvSq_GB.shp"))

  # The American surveys used buffered routes. This square is essentially 2x1km routes buffered by 
  # 250m already, aside from at the starts and ends. For most of the route, a 250 buffer will be 
  # similar to the American 500m buffer.

  # Buffering by the buffer amount
  buffered_squares <- st_buffer(Survey_squares_GB, Buffer_size)
  write_sf(buffered_squares, here::here("inter_data", "survey_squares", file_name))

  message("buffered shapefiles generated")

  ## Cleaning up
  rm(GB_grid)
  rm(BTO_data)
  rm(BTO_data_grid_squares)
  rm(Survey_squares_GB) 
  rm(buffered_squares)
  rm(file_name)
  rm(Scilly_squares)
} else {
  message("Buffered shapefiles already present - process complete")
}