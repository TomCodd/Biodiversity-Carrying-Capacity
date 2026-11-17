# This script runs through each script in turn. These scripts are designed such that if the outputs are present
# the script is skipped, so can be run frequently without adding to the processing burden.

# 1 - Filter settings ----

# if TRUE, only includes surveys with both visits present
Filter_By_Both_Visits <- TRUE

# if TRUE, allows filtering by segment
Filter_By_Segments <- TRUE

# Set the minimum number of completed segments
Min_Completed_Sections <- 10

# 2 - Package Checker ----
# a script to make sure all required packages are present, and install them if they aren't
source("Package_Checker.R")

# 3 - useful functions ----
# Functions needed to make some sections run
source("Useful_Functions")

# 4 - Raster processing ----
# where the raw land cover datasets are simplified and saved out.
source("Raster_preprocessing.R")

# 5 - The squares shapefile processing ----
# where the survey squares are extracted from the UK grid map, buffered, and saved.
source("Squares_shapefile_preprocessing.R")

# 6 - Meteorology dataset processing ----
# where the Meteorology datasets from the UK Met office are converted to a tif and saved.
source("Meteorology_data_preprocessing")

