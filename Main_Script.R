# This script runs through each script in turn. These scripts are designed such that if the outputs are present
# the script is skipped, so can be run frequently without adding to the processing burden.

#First, a script to make sure all required packages are present, and install them if they aren't
source("Package_Checker.R")

# Then the first data step, Raster processing - where the raw land cover datasets are simplified and saved out.
source("Raster_preprocessing.R")

# Then the squares shapefile - where the survey squares are extracted from the UK grid map, buffered, and saved.
source("Squares_shapefile_preprocessing.R")

