
# Filter settings ----

# Settings in if statements so they can be managed by Main script

# Sets the buffer size to 500, unless a different buffer size has already been set by the Main Script
if(!exists("Buffer_size")){
  Buffer_size <- 500
}

# Options are "min", "max", "mean" 
if(!exists("Early_Late_Temp_Aggregation")){
  Early_Late_Temp_Aggregation <- "min"
}

# Package import ----

library(sf)
library(terra)
library(tibble)
library(dplyr)
library(tidyr)
library(exactextractr)

# Starting extraction ----

message("Starting Land Cover and Meteorology data extraction to survey squares")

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

# Then, make sure its projected correctly
survey_squares <- st_transform(survey_squares, crs = "EPSG:27700")

# LC and Meteo extraction loop setup ----
# The limiting factor is going to be the land cover datasets, so they will be the selection criteria for the years

# Creates a list of the simplified land cover files
LC_files <- list.files(here::here("inter_data", "land_cover"))

# Clips them down to the years at the start of the file
LC_years <- substr(LC_files, 1, 4)

# Loops through each year
for(i in 1:length(LC_years)){

  filename <- paste0(LC_years[i], "_Met_LC_data_", Buffer_size, "m_", Early_Late_Temp_Aggregation, "_temp")

  # Wrapping everything in an if statement to stop it being processed if its already done
  if(!file.exists(here:here("inter_data", "combined_location_datasets", paste0(filename, ".rds")))){


    # LC extraction ----

    # Select the Land Cover dataset for this year
    Land_Cover <- terra::rast(here::here("inter_data", "land_cover", 
      paste0(LC_years[i], "_land_cover_simplified.tif")))
    
    squares_used_this_year <- unique(YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i], "square"])
    
    # Subset the shapefile to those squares
    year_squares_shp <- survey_squares[survey_squares$PLAN_NO %in% squares_used_this_year,]
        
    # Create a key for left_joining later
    year_squares_key <- as.data.frame(year_squares_shp[,"PLAN_NO"])

    # Set the ID column
    year_squares_key$ID <- rownames(year_squares_key)
    
    # extracting the raster data
    extracted_LC <- exact_extract(Land_Cover, year_squares_shp)

    # unbinding into a df
    bound_together <- dplyr::bind_rows(extracted_LC, .id = "ID")

    # Aggregating to sum the coverage fractions per square, then calculating pc coverage
    bound_together_agg <- bound_together %>%
    group_by(ID, value) %>% 
    summarise(coverage_fraction = sum(coverage_fraction)) %>%
    mutate(percentage = coverage_fraction / sum(coverage_fraction))
    
    # Cleaning up a column thats no longer needed
    bound_together_agg$coverage_fraction <- NULL

    # Formatting the ID column ahead of the merge
    bound_together_agg$ID <- as.character(bound_together_agg$ID)

    # merging
    bound_together_agg <- left_join(bound_together_agg, year_squares_key, by = "ID")
    
    # Cleaning up columns that are longer needed
    bound_together_agg$ID <- NULL
    bound_together_agg$geometry <- NULL

    # Add a year column
    bound_together_agg$year <- LC_years[i]

    



    # Meteo extraction ----

    # Create a list of the months the surveys took place in for that year
    months_that_year <- unique(YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i], "month"])

    # Then create a df with just the years and squares in
    year_temps <- data.frame(matrix(ncol = 3, nrow = 0))
    colnames(year_temps) <- c('PLAN_NO', 'geometry', 'mean_temp')

    # Then, loop through the months
    for(j in 1:length(months_that_year)){

      # Select the Meteorology dataset for this year and month (each band is a different month)
      monthly_mean_temp <- subset(rast(here::here("inter_data", "Meteorology", 
      paste0(LC_years[i], "_mean_monthly_temp.tif"))), s = months_that_year[j])

      # Extract the squares surveyed that month
      month_squares <- YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i] & 
        YearSquareMonth_dataset$month == months_that_year[j], "square"]

      # Subset the shapefile to those squares
      month_squares_shp <- survey_squares[survey_squares$PLAN_NO %in% month_squares,]
      
      # Then extract the data
      extract_temp <- exact_extract(monthly_mean_temp, month_squares_shp)

      # unbinding into a df
      temp_bound_together <- dplyr::bind_rows(extract_temp, .id = "ID")

      # Aggregating to sum the coverage fractions per square, then calculating pc coverage, then the proportional mean temp
      temp_bound_together_agg <- temp_bound_together %>%
        drop_na() %>% # first, remove NA's
        group_by(ID, value) %>% # Then group by
        summarise(coverage_fraction = sum(coverage_fraction)) %>% #find the sum of the coverage
        mutate(percentage = coverage_fraction / sum(coverage_fraction)) %>% # calculate the percentage
        mutate(mean_temp = sum(value * percentage)) # multiply to find weighted mean
    
      # Cleaning up columns that are no longer needed
      temp_bound_together_agg$coverage_fraction <- NULL
      temp_bound_together_agg$value <- NULL
      temp_bound_together_agg$percentage <- NULL


      # collapsing to unique values
      temp_bound_together_agg <- unique(temp_bound_together_agg)

      # Set the ID column
      month_squares_shp$ID <- rownames(month_squares_shp)

      # merging
      temp_bound_together_agg <- left_join(month_squares_shp, temp_bound_together_agg, by = "ID")
    
      # Cleaning up a column thats no longer needed
      temp_bound_together_agg$ID <- NULL
      
      # Then bind in to year temps
      year_temps <- rbind(year_temps, temp_bound_together_agg)
    }
  
    # Then, we need to do the aggregation if "mean" aggregation was used
    if(Early_Late_Temp_Aggregation == "mean"){
      year_temps <- year_temps %>%
        group_by(PLAN_NO, geometry) %>% 
        summarise(mean_temp = mean(mean_temp))
    }

    # LC and Meteo merge ----

    # Meteo has the shapefile geometries, so must be the master file
    combined_df <- left_join(year_temps, bound_together_agg)


    # export dataset ----
    # Save as an RDS file for data transfer
    saveRDS(combined_df, here:here("inter_data", "combined_location_datasets", paste0(filename, ".rds")))

    # And as a shapefile for checking manually
    write_sf(combined_df, here:here("inter_data", "combined_location_datasets", paste0(filename, ".shp")))



## Cleaning up
#rm(GB_grid)
    
  } else {
  message(paste0("Combined Met_LC dataset '", filename, "' already exists in inter_data/combined_location_datasets, skipping"))
  }
}
