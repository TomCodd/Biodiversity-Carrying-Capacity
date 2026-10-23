library(sf)


-----------------


# Data reading
BTO_data <- read.csv("data/BTO_BBS_bird_dataset.csv") # Reads in Breeding Bird data
GB_grid <- read_sf("data/OS_Grid/gb-grids_6517532/1km_grid_region.shp") # Reads in OS Grid data


-----------------


# Consolidating BBS Data - total counts and extrapolated total counts.
BTO_data$total_count <- rowSums(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)
#BTO_data$total_count_extrapolated <- rowMeans(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)*10

# Consolidating distance bands - total count across all bands is the key
BTO_totals <- aggregate(BTO_data$total_count, list(BTO_data$year, BTO_data$square, BTO_data$visit, BTO_data$species_code), FUN=sum)
names(BTO_totals) <- c("year", "square", "visit", "species_code", "total_count")

# Consolidating Early/Late visits - highest value for each species used
BTO_base_data <- aggregate(BTO_totals$total_count, list(BTO_totals$year, BTO_totals$square, BTO_totals$species_code), FUN=max)
names(BTO_base_data) <- c("year", "square", "species_code", "total_count")

# Finding the number of species in each square
BTO_Species_Richness <- aggregate(BTO_base_data$species_code, list(BTO_base_data$year, BTO_base_data$square), FUN = length)
names(BTO_Species_Richness) <- c("year", "square", "number of species")

# Reformatting to wide
BTO_Species_Richness_Wide <- reshape(BTO_Species_Richness, direction = "wide", idvar = "square", v.names = "number of species", timevar = "year")
name_order <- c(1, head(order(names(BTO_Species_Richness_Wide)), -1)) #Creates column name order. Sets column 1 to the first position, then removes the last element [head(...)-1] which removes the other 1 element
BTO_Species_Richness_Wide <- BTO_Species_Richness_Wide[ , name_order] #Reorders the columns


# Finding the number of years covered for each square
Years_covered <- aggregate(BTO_Species_Richness$year, list(BTO_Species_Richness$square), FUN = paste)
Years_covered$number_of_years <- NA
Years_covered$years_list <- ""

# Expanding out the lists created above
for(i in 1:nrow(Years_covered)){
  Years_covered[i, "years_list"] <- paste0(unlist(Years_covered[i,"x"]), collapse = ", ")
  Years_covered[i, "number_of_years"] <- length(unlist(Years_covered[i,"x"]))
}

# Removing the list column
Years_covered$x <- NULL

# Renaming
names(Years_covered)[1] <- "square"

# examining the number of years covered
summary(Years_covered$number_of_years)
hist(Years_covered$number_of_years)


----------------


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

plot(Survey_squares_GB)

# Plan is to extract the other squares from their dataset when its available, merge them together, buffer by 100m,
# Then run a for loop over each tif file, clipping to that shapefile, saving out, then unloading the tif. When 
# all the tifs are clipped, I'll analyse them, quantify the dataset, then link them to the BBS

# Also need to rationalise the BBS data - consolidate the columns into total views (we don't need the sections at
# this stage). Done some already. However, need to decide what the protocol is for incomplete sections, which insert
# NA's into the data. Currently its set to find the total. Alternatives are to find the mean count for each species 
# among the completed sections and multiply by 10 to approximate what a full transect would have included. Or to find
# the minimum number of sections in the entire dataset, and limit the data to this length. However, only 4 sections
# are needed (anything less than that and the square is deemed uncoverable), so that would severely hamper results.

# Personally I think the mean and extrapolate option the most suitable, or the max for pure certainty, especially wrt
# rare species. 

# Should mean then be rounded to a whole number? Is a whole number relevant for this? For species richness, no. For 
# effective number of species, it could do. Best abandon the mean idea for now until I know the intricacies. 