library(sf)
library(ggplot2)
library(reshape2)

# -----------------


# Data reading
BTO_data <- read.csv("data/BTO_BBS_bird_dataset.csv") # Reads in Breeding Bird data
GB_grid <- read_sf("data/OS_Grid/gb-grids_6517532/1km_grid_region.shp") # Reads in OS Grid data


# -----------------

# Consolidating BBS Data - total counts and extrapolated total counts.
BTO_data$total_count <- rowSums(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)
#BTO_data$total_count_extrapolated <- rowMeans(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)*10

# Consolidating distance bands - total count across all bands is the key
BTO_totals <- aggregate(BTO_data$total_count, list(BTO_data$year, BTO_data$square, BTO_data$visit, BTO_data$species_code), FUN=sum)
names(BTO_totals) <- c("year", "square", "visit", "species_code", "total_count")

#### Consolidating Early/Late visits - highest value for each species used - using the max between both runs for each species. question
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

# This finds the number of squares which have over x number of years covered
# nrow(Years_covered[Years_covered$number_of_years > 15,])

# Meeting request - map the number of transects covered, and create graphs filtering for that number.
# Note reads: Plot line graph of how many squares cover x years, then repeat filtering for how many transects covered
# So need how many years covered, then a count of those values 


# Counting the number of missed sections
BTO_data$segments_covered <- 10-rowSums(is.na(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")]))

# Data can have early and late visits - worth checking that those two values aren't different in terms of segment numbers. I can't
# imagine practically why there would be any change, unless different times of the year and sample area has changed.

# First, sort out the unique data - unique combos of year, square, visit time, and segments covered. This is survey metadata
unique_sample_methods <- unique(BTO_data[,c("year", "square", "visit", "segments_covered")])

# Then, need to simplify down to unique year, square, and segments covered
unique_YSSeg <- unique(unique_sample_methods[,c("year", "square", "segments_covered")])

# Finds which years and squares have duplicated values for year and square
interyear_segment_change <- unique_YSSeg[duplicated(unique_YSSeg[,c("year", "square")]),]

# Then to expand - select based on those years and squares, by creating ID based on those columns and selecting by them

# Create YearSquare_ID
interyear_segment_change$YearSquare_ID <- paste0(interyear_segment_change$year, "_", interyear_segment_change$square)
unique_sample_methods$YearSquare_ID <- paste0(unique_sample_methods$year, "_", unique_sample_methods$square)

# Select based on that ID
interyear_segment_change_expanded <- unique_sample_methods[unique_sample_methods$YearSquare_ID %in% interyear_segment_change$YearSquare_ID,]

#### Functional data question - what do we do where there are multiple surveys in each square each year, some with different numbers of segments?
# At the moment we're using max for each species count per square per year. At the end of the day I'm assuming that the fact the entire
# segment has been checked in that year is the main thing (or the largest proportion that has been checked). Therefore for each square year, the 
# max number of segments covered should be pointed out. 

# So, should create a key of YearSquare_IDs and the maximum number of segments covered that year, then left join in
BTO_MaxSegment <- aggregate(BTO_data$segments_covered, list(BTO_data$year, BTO_data$square), FUN=max)
names(BTO_MaxSegment) <- c("year", "square", "max_seg_covered")

# Then should assign YearSquare_IDs
BTO_MaxSegment$YearSquare_ID <- paste0(BTO_MaxSegment$year, "_", BTO_MaxSegment$square)

# Those are the total segment values we should be using.

# To get the graph we want, we need the number of squares with at least x years of coverage. Then need to remove squares as their segments fail.
# "A graph of how many squares cover x number of years"
# Need a df of squares and the years they cover again.
# Then have two options - either remove the surveys that don't meet the coverage requirement, or remove entire squares that have incomplete 
# surveys in them
# Option 1 is much better, preserves more data. 

# Want a df of squares, the years they cover, then run  functions over it to count frequency of each number to generate a new table 


# Finding the number of years covered for each square
Years_covered_2 <- aggregate(BTO_MaxSegment$year, list(BTO_MaxSegment$square), FUN = paste)
Years_covered_2$number_of_years <- NA
#Years_covered_2$years_list <- ""

# Expanding out the lists created above
for(i in 1:nrow(Years_covered_2)){
  #Years_covered_2[i, "years_list"] <- paste0(unlist(Years_covered_2[i,"x"]), collapse = ", ")
  Years_covered_2[i, "number_of_years"] <- length(unlist(Years_covered_2[i,"x"]))
}

# Removing the list column
Years_covered_2$x <- NULL

# Renaming
names(Years_covered_2)[1] <- "square"

# Getting an output of frequencies
years_covered_table <- as.data.frame(table(Years_covered_2$number_of_years))

# Reverse cumulative frequency
rev(cumsum(rev(years_covered_table$Freq)))

# Setting up variables for the loop
number_of_segments_labels <- c("Four", "Five", "Six", "Seven", "Eight", "Nine", "Ten")
number_of_segments_numbers <- 4:10
base_df_cumfreq <- data.frame("Number of years" = c(1:31))

# Looping the same as above, but will iteratively add to a base df

# Loop runs through the segment number options outlined above
for(i in 1:length(number_of_segments_numbers)){

  # Subsets the df to select those segment numbers
  Data_subset <- BTO_MaxSegment[BTO_MaxSegment$max_seg_covered >= number_of_segments_numbers[i],]

  # Aggregates to collapse the length and paste the years list
  Years_covered_temp <- aggregate(Data_subset$year, list(Data_subset$square), FUN = paste)

  # Creates new column for the number of years
  Years_covered_temp$number_of_years <- NA

  # loops through to give the length of each variable list created in the last step (the number of years)
  for(j in 1:nrow(Years_covered_temp)){
  Years_covered_temp[j, "number_of_years"] <- length(unlist(Years_covered_temp[j,"x"]))
  }

  # Gives the frequency of each value
  Years_covered_temp_table <- as.data.frame(table(Years_covered_temp$number_of_years))

  # Reverse cumulative frequency of those frequencies are added to the base df
  base_df_cumfreq[number_of_segments_labels[i]] <- rev(cumsum(rev(Years_covered_temp_table$Freq)))
}

# Base df renamed
names(base_df_cumfreq) <- c(
  "Number of years", 
  "Four or more segments", 
  "Five or more segments", 
  "Six or more segments", 
  "Seven or more segments", 
  "Eight or more segments", 
  "Nine or more segments", 
  "Ten segments")

# Now to plot it

# First, melt to long for ggplot2, then rename columns
melted_cumfreq <- melt(base_df_cumfreq, id = "Number of years")
names(melted_cumfreq) <-   c("x", "Variable", "y")

  
  c("Number of Years", "Segments covered", "Number of Squares")

# And next, to plot
ggplot(data = melted_cumfreq, aes(x = x, y = y, color = Variable)) + 
  geom_line() +
  labs(x = "Years covered", y = "Number of squares", title = "The effect of filtering by number of segments completed") +
  theme(plot.title = element_text(hjust = 1)) +
  scale_x_continuous(breaks = seq(0, 32, by = 2)) +
  scale_y_continuous(breaks = seq(0, 7500, by = 500)) +
  theme_light() + 
  theme(plot.title = element_text(hjust = 0.5, size = 15), axis.text = element_text(size = 11), axis.title = element_text(size = 13))

# -----------------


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



# Meteorology - different Early/late species list analysis ----

# Meteorology is different for the different runs, early or late. Including both runs would be 
# more complex. So I shall investigate to see if thats needed. In the first instance, this will
# be by examining if there are species in the Early run that aren't in the Late, AND vice versa. 
# If one run has all the birds of the other and a few more, thats ok. If one has more species 
# than the other, while missing some species from the other, then its a problem. 


# Finding the species in each square, separating Early and Late
BTO_Species_EL <- aggregate(BTO_totals$species_code, list(BTO_totals$year, BTO_totals$square, BTO_totals$visit), FUN = paste)
names(BTO_Species_EL) <- c("year", "square", "visit", "Species_list")

# Current work plan:
# Create a difference column for items from x missing in y
# Then create a difference for items from y missing in x
# Create an NA count column for those two columns
# 2 blanks will mean the same birds are present in each, 1 blank will mean one visit has an more species but includes all of the other
# runs species, and no blanks means different species on both days (bad for this) 

# Create Yearsquare ID
BTO_Species_EL$YearSquare_ID <- paste0(BTO_Species_EL$year, "_", BTO_Species_EL$square)

# Create a column for the number of visits. currently, each row represents a visit, so the entire column = 1
BTO_Species_EL$visit_no <- 1

# Aggregate to add up based on YearSquare_ID
BTO_visitnumbers <- aggregate(BTO_Species_EL$visit_no, list(BTO_Species_EL$YearSquare_ID), FUN=sum)

# We now know 92.1% have two visits, 7.9% only have 1.

# Create a list of double visit Yearsquares
Double_Visits <- BTO_visitnumbers[BTO_visitnumbers$x == 2, "Group.1"]

BTO_Species_EL_Double <- BTO_Species_EL[BTO_Species_EL$YearSquare_ID %in% Double_Visits, ]

# Finally, a way that works
library(tidyr)
BTO_Species_EL_Wide <- data.frame(pivot_wider(BTO_Species_EL_Double, names_from = c("visit"), values_from = "Species_list"))

# set differences don't like it if there are the same entries in each side. it means an empty list, which it won't populate, 
# therefore leading to an incorrect number of outputs for the new column, therefore not applying. 
BTO_Species_EL_Wide$E_not_L <- NA
BTO_Species_EL_Wide$L_not_E <- NA

for(i in 1:nrow(BTO_Species_EL_Wide)){

  Early_list <- unlist(BTO_Species_EL_Wide[i, "E"])
  Late_list <- unlist(BTO_Species_EL_Wide[i, "L"])

  if(length(Early_list[Early_list %!in% Late_list])){
    BTO_Species_EL_Wide[i, "E_not_L"] <- 1
  }

  if(length(Late_list[Late_list %!in% Early_list])){
    BTO_Species_EL_Wide[i, "L_not_E"] <- 1
  }
}

BTO_Species_EL_Wide$unique_both_trip <- BTO_Species_EL_Wide$E_not_L + BTO_Species_EL_Wide$L_not_E

table(BTO_Species_EL_Wide$unique_both_trip)

length(unique(BTO_Species_EL$YearSquare_ID))

nrow(BTO_Species_EL_Wide)

