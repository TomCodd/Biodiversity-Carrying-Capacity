# Testing to see how it works on a single square

library(sf)
library(raster)

# Reads in a subsetted, buffered shapefile, prepared in script "Squares_shapefile_preprocessing.R"
BBS_Survey_Squares <- read_sf(here::here("inter_data", "survey_squares", "SurvSq_GB_500m.shp"))

# Reads in a simplified raster, prepared in script "Raster_preprocessing.R"
Land_Cover_2017 <- raster(here::here("inter_data", "land_cover", "2017_land_cover_simplified.tif"), package = "raster")

# Creates a test shapefile to experiment with. 1 is the scilly isles, which is problematic - trying 1000
test_shapefile <- BBS_Survey_Squares[1000,]

# First, crop the raster down to the extent
clipped_raster <- crop(Land_Cover_2017, test_shapefile)

# Then, mask to the extent. Cropping alone does not reproduce the curved edge of the boundary on the .shp
clipped_raster_2 <- mask(clipped_raster, test_shapefile)

# Can convert rasters to df, then table
testing_unlist <- as.data.frame(table(as.data.frame(clipped_raster_2)))

# Then rename to make the code work better
names(testing_unlist) <- c("Class", "Freq")

# Then can do maths
pixel_total <- sum(testing_unlist$Freq)




writeRaster(clipped_raster_2, here::here("inter_data", "land_cover", "test_2.tif"), format = "GTiff", overwrite = TRUE)


clipped_raster$X2017_land_cover_simplified

# Filter settings ----

# Sets the buffer size to 500, unless a different buffer size has already been set by the Main Script
if(!exists("Buffer_size")){
  Buffer_size <- 500
}

# Settings in if statement so it can be managed by Main script
# Options are "min", "max", "mean" 
if(!exists("Early_Late_Temp_Aggregation")){
  Early_Late_Temp_Aggregation <- "min"
}

# Package import ----

library(sf)
library(raster)

# Starting extraction ----

message("Starting Land Cover and Meteorology data extraction to survey squares")

# Want to check theres a file present, and stop if there is
# Then want to go through each 

# Wrapping everything in an if statement to stop it being processed if its already done
if(!file.exists(here:here("inter_data", "combined_location_datasets", paste0("Met_LC_data", Buffer_size, ".rds")))){

  # SquareYear dataset import & secondary filtering ----

  message("Importing YearSquareMonth Dataset")

  # Reads in the combo of years and squares the BBS uses. File was created in the BTO_BBS_preprocessing.R script
  YearSquareMonth_dataset <- readRDS(here::here("inter_data", "BTO_BBS", "YearSquareMonth_dataset.rds"))

  # If we want the min or max temp (i.e. from early only or late only), then we can aggregate the months now, by min or max
  if(Early_Late_Temp_Aggregation %in% c("min", "max")){
    YearSquareMonth_dataset <- aggregate(YearSquareMonth_dataset$month, list(YearSquareMonth_dataset$year, YearSquareMonth_dataset$square), FUN = Early_Late_Temp_Aggregation)
    names(YearSquareMonth_dataset) <- c("year", "square", "month")
  }

  # Shapefile import ----

  # First, need to find the file name
  shapefile_file_name <- paste0("SurvSq_GB_", Buffer_size, "m.shp")

  # Then import the survey squares of the buffer being analysed
  survey_squares <- read_sf(here::here("inter_data", "survey_squares", shapefile_file_name))

  # LC and Meteo extraction loop setup ----
  # The limiting factor is going to be the land cover datasets, so they will be the selection criteria for the years

  # Creates a list of the simplified land cover files
  LC_files <- list.files(here::here("inter_data", "land_cover"))

  # Clips them down to the years at the start of the file
  LC_years <- substr(LC_files, 1, 4)

  # Loops through each year
  for(i in 1:length(LC_years)){

    # LC extraction ----

    # Select the Land Cover dataset for this year
    Land_Cover <- raster(here::here("inter_data", "land_cover", 
      paste0(LC_years[i], "_land_cover_simplified.tif")), package = "raster")
    
    squares_used_this_year <- unique(YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i], "square"])
    
    # Subset the shapefile to those squares
    year_squares_shp <- survey_squares[survey_squares$PLAN_NO %in% squares_used_this_year,]
    
    # Then, mask the LC file for this year to the extent (masking saves ~8s, or ~22% time)
    clipped_LC <- mask(Land_Cover, year_squares_shp)

    # Then extract the data
    extracted_LC <- extract(clipped_LC, year_squares_shp)





    # Create a list of the months the surveys took place in for that year
    months_that_year <- unique(YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i], "month"])

    # Then create a df with just the years and squares in
    year_temps <- data.frame(matrix(ncol = 3, nrow = 0))
    colnames(year_temps) <- c('square', 'year', 'temp')

    # Then, loop through the months
    for(j in 1:length(months_that_year)){

      # Select the Meteorology dataset for this year and month (each band is a different month)
      monthly_mean_temp <- raster(here::here("inter_data", "Meteorology", 
      paste0(LC_years[i], "_mean_monthly_temp.tif")), package = "raster", band = months_that_year[j])

      # Extract the squares surveyed that month
      month_squares <- YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i] & 
        YearSquareMonth_dataset$month == months_that_year[j], "square"]

      # Subset the shapefile to those squares
      month_squares_shp <- survey_squares[survey_squares$PLAN_NO %in% month_squares,]

      # Then, mask the meteorology file for this month to the extent (masking saves ~8s, or ~22% time)
      clipped_m_mean_temp_2 <- mask(monthly_mean_temp, month_squares_shp)

      # Then extract the data
      extract_temp_test <- extract(clipped_m_mean_temp_2, month_squares_shp)

      # average (mean) it
      extract_temp_test_mean <- lapply(extract_temp_test, FUN=mean, na.rm = TRUE)

      #Then apply to the shapefile
      month_squares_shp$ext_temp <- unlist(extract_temp_test_mean)
      
      # Test temp merge and export
      # write_sf(month_squares_shp, paste0("inter_data/Test_data_extraction",Buffer_size, "m.shp"))
      # Seems to be working!

      # Creates a df of the values
      monthly_contribution <- data.frame(square = month_squares_shp$PLAN_NO, year = rep.int(LC_years[i], nrow(month_squares_shp)), temp = month_squares_shp$ext_temp)

      year_temps <- rbind(year_temps, monthly_contribution)
    }
  
    # Then, we need to do the aggregation if "mean" aggregation was used
    if(Early_Late_Temp_Aggregation == "mean"){
      year_temps <- aggregate(year_temps$temp, list(year_temps$year, year_temps$square), FUN = Early_Late_Temp_Aggregation)
      names(year_temps) <- c("year", "square", "temp")
    }





    

  }
} else {
  message(paste0("Combined Met_LC dataset for ", Buffer_size, "m buffer already exists in inter_data/combined_location_datasets"))
}



times <- c()
for( i in 1:3){
  time_1 <- Sys.time()

  extract_temp_test <- extract(clipped_m_mean_temp_2, month_squares_shp)


  # method goes here

  time_2 <- Sys.time()
  times <- c(times, time_2-time_1)
}

message(paste0("Time taken: ", mean(times)))



times <- c()
for( i in 1:3){
  time_1 <- Sys.time()

  extract_temp_test <- extract(monthly_mean_temp, month_squares_shp)


  # method goes here

  time_2 <- Sys.time()
  times <- c(times, time_2-time_1)
}

message(paste0("Time taken: ", mean(times)))



times <- c()
for( i in 1:3){
  time_1 <- Sys.time()



      clipped_m_mean_temp_2 <- mask(monthly_mean_temp, month_squares_shp)
    # method goes here

  time_2 <- Sys.time()
  times <- c(times, time_2-time_1)
}
  