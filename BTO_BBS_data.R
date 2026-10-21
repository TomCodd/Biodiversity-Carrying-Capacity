library(sf)

# Data reading
BTO_data <- read.csv("data/BTO_BBS_bird_dataset.csv") # Reads in Breeding Bird data
GB_grid <- read_sf("data/OS_Grid/gb-grids_6517532/1km_grid_region.shp") # Reads in OS Grid data

length(unique(BTO_data$square)) # Outputs the number of different squares used in BBS
BTO_data_grid_squares <- unique(BTO_data$square) # Creates list of the squares used in BBS

# Checks the GB grid squares are all unique
length(GB_grid$PLAN_NO) == length(unique(GB_grid$PLAN_NO))

# Seeing if any of the BBS squares aren't in the GB grid
table(BTO_data_grid_squares %in% GB_grid$PLAN_NO)

# Not all of the BBS grids are from the GB grid system. 
# Any in Northern Ireland are going to be in the Irish grid system.

`%!in%` = Negate(`%in%`) # Not in function https://stackoverflow.com/questions/38351820/negation-of-in-in-r

# Extracting non-GB squares
Non_GB_BBS_squares <- BTO_data_grid_squares[BTO_data_grid_squares %!in% GB_grid$PLAN_NO]

# Unfortunately, most likely due to the PHP security issue, a number of sites and official datasets are 
# unavailable currently. Including the BTO site containing the grids, hence extracting them from OS data, 
# and the Irish OS service (https://store.tailte.ie/). Doing what I can with the data I can access. 21/10/26

# Subset the grid squares to include only the relevant ones
Survey_squares_GB <- GB_grid[GB_grid$PLAN_NO %in% BTO_data_grid_squares, ]



# Plan is to extract the other squares from their dataset when its available, merge them together, buffer by 100m,
# Then run a for loop over each tif file, clipping to that shapefile, saving out, then unloading the tif. When 
# all the tifs are clipped, I'll analyse them, quantify the dataset, then link them to the BBS

