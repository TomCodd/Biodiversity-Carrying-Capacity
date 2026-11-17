# This script checks what packages are installed already, and installs the packages required to run this project
# if they are missing

# First, a list of packages needed
packages <- c(
  "raster", # used in Raster_preprocessing.R and Meteorology_data_preprocessing.R
  "sf", # used in Squares_shapefile_preprocessing.R
  "here" # Used throughout, to allow cross-OS folder navigation
  )

# Then, use setdiff to work out which are missing, and install them
install.packages(setdiff(packages, rownames(installed.packages())))  