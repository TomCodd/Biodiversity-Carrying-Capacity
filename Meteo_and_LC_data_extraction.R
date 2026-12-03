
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
# And a check to make sure the inputted option is viable
if(Early_Late_Temp_Aggregation %in% c("min", "max", "mean")){
} else {
  stop("Early_Late_Temp_Aggregation input is not correct. Please input one of the following options: 'min', 'max', or 'mean'.")
}

# Package import ----

library(here)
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
LC_files <- list.files(here::here("inter_data", "land_cover"), pattern = ".tif")

# Clips them down to the years at the start of the file
LC_years <- substr(LC_files, 1, 4)

# Loops through each year
for(i in 1:length(LC_years)){

  filename <- paste0(LC_years[i], "_Met_LC_data_", Buffer_size, "m_", Early_Late_Temp_Aggregation, "_temp")

  # Wrapping everything in an if statement to stop it being processed if its already done
  if(!file.exists(here::here("inter_data", "combined_location_datasets", paste0(filename, ".rds")))){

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
    # Setting NA values to water - they only occur when the square stretches to the sea
    extracted_LC <- exact_extract(Land_Cover, year_squares_shp, default_value = 6)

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

    
    # LC Model prep maths ----

    # lc.q0 looks to just be the number of different land cover types in the area - i.e. species richness variant
    # Not actually used, but useful to know
    bound_together_agg <- bound_together_agg %>%
      group_by(PLAN_NO) %>% # Creates a sub-group for each PLAN_NO
      mutate(LCtypetot = length(unique(value))) # and calculates the length of that sub group - then creates a col 
                                                # with that value

    # lc.q1 looks... odd. Its using exp of shanon diversity to get effective number of species 
    # (https://scikit.bio/docs/latest/generated/skbio.diversity.alpha.shannon.html)
    # But I can find no one else using this - they just use the shannon diversity (without the exp):
    # https://ec.europa.eu/eurostat/documents/205002/769457/LUCAS2009_M1-LandscapeIndicators_20090000.pdf
    # https://modis.ornl.gov/documentation/shannon.html
    # https://karolinum.cz/data/clanek/4021/Geographica_2_2012_final_Dusek.pdf
 
    # Calculate the Shannon Diversity of land cover types (LCShanDiv), and the effective number of species 
    # (exponent of shannon diversity) - LCShanENS. Not really used for landscapes, but we'll include it in 
    # case we want it... Yacob used it
    bound_together_agg <- bound_together_agg %>%
      group_by(PLAN_NO) %>% # Creates a sub-group for each PLAN_NO
      mutate(LCShanDiv = -sum(percentage * base::log(percentage)), # Calculates Shannon Index in that group
        LCShanENS = exp(-sum(percentage * base::log(percentage))))  # Calculates Shannon ENS in that group
    
    # Calculate the squared LC proprtion values
    bound_together_agg$LC_pc_sq <- bound_together_agg$percentage^2

    # Calculate the squared q1 equivalent values
    bound_together_agg$LC_SDiv_sq <- bound_together_agg$LCShanDiv^2
    bound_together_agg$LC_ENS_sq <- bound_together_agg$LCShanENS^2

    # Convert to wide format
    LC_data_wide <- bound_together_agg %>% 
      pivot_wider(
        names_from = value,
        values_from = c(percentage, LC_pc_sq),
        values_fill = 0)


    # Meteo extraction ----

    # Create a list of the months the surveys took place in for that year
    months_that_year <- sort(unique(YearSquareMonth_dataset[YearSquareMonth_dataset$year == LC_years[i], "month"]))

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

    rm(j)
  
    # Meteo model prep maths ----
    
    # Then, we need to do the aggregation if "mean" aggregation was used
    if(Early_Late_Temp_Aggregation == "mean"){
      year_temps <- year_temps %>%
        group_by(PLAN_NO, geometry) %>% 
        summarise(mean_temp = mean(mean_temp))
    }

    # And calculate the temp squared value
    year_temps$mean_t_sq <- year_temps$mean_temp^2

    # LC and Meteo merge ----

    # Meteo has the shapefile geometries, so must be the master file
    combined_df <- base::merge(year_temps, LC_data_wide, by = 'PLAN_NO')

    # export dataset ----
    # Save as an RDS file for data transfer
    saveRDS(combined_df, here::here("inter_data", "combined_location_datasets", paste0(filename, ".rds")))

    # And as a shapefile for checking manually
    write_sf(combined_df, here::here("inter_data", "combined_location_datasets", paste0(filename, ".shp")))



    # Cleaning up
    rm(bound_together, bound_together_agg, combined_df, LC_data_wide, month_squares_shp, 
    temp_bound_together, temp_bound_together_agg, year_squares_key, year_squares_shp, year_temps,
    extract_temp, extracted_LC, filename, Land_Cover, month_squares, monthly_mean_temp, months_that_year, 
    squares_used_this_year)

    
  } else {
  message(paste0("Combined Met_LC dataset '", filename, "' already exists in inter_data/combined_location_datasets, skipping"))
  }

}


# Cleaning up
rm(survey_squares, YearSquareMonth_dataset, i, LC_files, LC_years, shapefile_file_name)

message("cleanup successful")