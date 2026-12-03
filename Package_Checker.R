# This script checks what packages are installed already, and installs the packages required to run this project
# if they are missing

`%!in%` = Negate(`%in%`) 

# First, a list of packages needed
packages <- c(
  "terra", # used in Raster_preprocessing.R, Meteorology_data_preprocessing.R, and Meteo_and_LC_data_extraction.R
  "sf", # used in Squares_shapefile_preprocessing.R and Meteo_and_LC_data_extraction.R
  "here", # Used throughout, to allow cross-OS folder navigation
  "tibble", # used in Squares_shapefile_preprocessing.R and Meteo_and_LC_data_extraction.R
  "dplyr", # used in Meteo_and_LC_data_extraction.R
  "exactextractr", # used in Meteo_and_LC_data_extraction.R
  "rstan",
  "loo",
  "cmdstanr",
  "posterior",
  "bayesplot"
  )
  
# Custom installer - https://mc-stan.org/cmdstanr/
if("cmdstanr" %!in% installed.packages()){
  # we recommend running this in a fresh R session or restarting your current session
  install.packages("cmdstanr", repos = c('https://stan-dev.r-universe.dev', getOption("repos")))
  cmdstanr::install_cmdstan()
}

# Then, use setdiff to work out which are missing, and install them
install.packages(setdiff(packages, rownames(installed.packages())))