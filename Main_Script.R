# This script runs through each script in turn. These scripts are designed such that if the outputs are present
# the script is skipped, so can be run frequently without adding to the processing burden.

# 1 - Filter settings ----

# Select the month numbers for the months we want to study - 4, 5, 6 is April, May, June. 1:8 will include all months.
Select_Months <- c(4, 5, 6)

# TRUE or FALSE. If TRUE, only includes surveys with both visits present (BTO_BBS_preprocessing.R)
Filter_By_Both_Visits <- TRUE

# TRUE or FALSE. If TRUE, allows filtering by segment (BTO_BBS_preprocessing.R)
Filter_By_Segments <- TRUE

# Set the minimum number of completed segments (BTO_BBS_preprocessing.R)
Min_Completed_Sections <- 10

# Set the buffer size to process (in meters). i.e. how much the survey squares are buffered by, and the data is extracted from
# (Squares_shapefile_preprocessing.R, Meteo_and_LC_data_extraction.R)
Buffer_size <- 500

# Options are "min", "max", "mean". Sets how the temperature is aggregated. min takes the date from the first visit (which is usually
# in the more variable season, and more likely to be spring, where the breeding activity is highest), max is the latest, mean is the 
# mean temperature between the two. However, some of these visits are 2-3 months apart, so the average might be odd. 
Early_Late_Temp_Aggregation <- "min"

# Options are "mean_3", "mean_2_earlier", "mean_2_later", and "single_year". mean_3 takes the mean biodiversity across 
# three years, centered on the year inputted. mean_2_earlier takes the mean of the year in question and the year before. 
# mean_2_later takes the mean of the year in question and the year after. single_year only takes the single year. 
Biodiversity_Aggregation <- "mean_3"

# This is the first year you want to compare - e.g. for 2018 - 2023 comparison, this would be 2018. 
Comparison_Year_1 <- 2018

# This is the second year you want to compare - e.g. for 2018 - 2023 comparison, this would be 2023.
Comparison_Year_2 <- 2023


# 2 - Run the scripts ----

## 1 - Package Checker ----
# a script to make sure all required packages are present, and install them if they aren't
source("Package_Checker.R")

## 2 - useful functions ----
# Functions needed to make some sections run
source("Useful_Functions.R")

## 3 - BTO_BBS proprocessing ----
# where the BTO dataset is processed.
source("BTO_BBS_preprocessing.R")

## 4 - Raster proprocessing ----
# where the raw land cover datasets are simplified and saved out.
source("Raster_preprocessing.R")

## 5 - The squares shapefile proprocessing ----
# where the survey squares are extracted from the UK grid map, buffered, and saved.
source("Squares_shapefile_preprocessing.R")

## 6 - Meteorology dataset proprocessing ----
# where the Meteorology datasets from the UK Met office are converted to a tif and saved.
source("Meteorology_data_preprocessing.R")

## 7 - Meteorology and Land Cover data extraction ----
# where data is extracted from the Meteorology and Land Cover datasets 
source("Meteo_and_LC_data_extraction.R")

## 8 - Generate Model-Ready Data ----
# where data is extracted from the Meteorology and Land Cover datasets 
source("Pre_Model_Comparison_And_Aggregation.R")

## 9 - Run Model Fitting ----
# where data is extracted from the Meteorology and Land Cover datasets 
source("Model_Fitting.R")

