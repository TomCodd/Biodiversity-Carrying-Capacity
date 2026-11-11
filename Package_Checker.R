# This script checks what packages are installed already, and installs the packages required to run this project
# if they are missing

# First, a list of packages needed
packages <- c(
  "raster", # used in Raster_preprocessing.R
  "sf", # used in Squares_shapefile_preprocessing.R
  "ncdf4" # used in Meteorology_data_preprocessing.R
  )

# Then, use setdiff to work out which are missing, and install them
install.packages(setdiff(packages, rownames(installed.packages())))  