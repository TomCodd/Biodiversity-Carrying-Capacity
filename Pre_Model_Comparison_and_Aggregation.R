

# N is just the total number of observations - in our case, the total number of valid Squares after filtering, with matching comparisons
# In the american data that would be expanded upon because each route was long enough to split into three distinct different routes, so 
# it was oftentimes that N = 3R, but not in the UK 

# R and O is just the total number of different squares again and different observers, respectively - but its only T2 observers?

# Packages ----
library(dplyr)

# Filter settings ----

# Settings in if statements so they can be managed by Main Script
if(!exists("Select_Months")){
  Select_Months <- c(4, 5, 6)
}

if(!exists("Filter_By_Both_Visits")){
  Filter_By_Both_Visits <- TRUE
}

if(!exists("Filter_By_Segments")){
  Filter_By_Segments <- TRUE
}

if(!exists("Min_Completed_Sections")){
  Min_Completed_Sections <- 10
}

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

# Options are "mean_3", "mean_2_earlier", "mean_2_later", and "single_year". mean_3 takes the mean biodiversity across 
# three years, centered on the year inputted. mean_2_earlier takes the mean of the year in question and the year before. 
# mean_2_later takes the mean of the year in question and the year after. single_year only takes the single year. 
if(!exists("Biodiversity_Aggregation")){
  Biodiversity_Aggregation <- "mean_3"
}
# And a check to make sure the inputted option is viable
if(Biodiversity_Aggregation %in% c("mean_3", "mean_2_earlier", "mean_2_later", "single_year")){
} else {
  stop("Biodiversity_Aggregation input is not correct. Please input one of the following options: 'mean_3', 'mean_2_earlier', 
  'mean_2_later', or 'single_year'.")
}


# This is the first year you want to compare - e.g. for 2018 - 2023 comparison, this would be 2018. 
if(!exists("Comparison_Year_1")){
  Comparison_Year_1 <- 2018
}

# This is the second year you want to compare - e.g. for 2018 - 2023 comparison, this would be 2023.
if(!exists("Comparison_Year_2")){
  Comparison_Year_2 <- 2023
}


# Comparison Filter Checks 1 (pre data import) ----
# Need to make sure that the comparison filter options are viable - i.e. we have all the years needed to do the comparison.
# First, basic, non-overlapping checks. must be 3 years between for mean_3, or 2 for the mean_2 methods.
Comparison_Year_1 <- as.numeric(Comparison_Year_1)
Comparison_Year_2 <- as.numeric(Comparison_Year_2)
year_difference <- Comparison_Year_2 - Comparison_Year_1

if(Biodiversity_Aggregation == "mean_3" & year_difference < 3){
  stop(paste0("Process stopped - not enough of a gap. Please ensure there is at least a 3 year gap between comparison years
  when using the mean_3 biodiversity aggregation method."))
}

if(Biodiversity_Aggregation %in% c("mean_2_earlier", "mean_2_later") & year_difference < 2){
  stop("Process stopped - not enough of a gap. Please ensure there is at least a 2 year gap between comparison years
  when using the mean_2_earlier or mean_2_later biodiversity aggregation methods.")
}

# Then, the checks for the shoulder years, if used
# First, pull the file names for the meteorology and land cover datasets we have
list_of_years <- list.files(here::here("inter_data", "combined_location_datasets"))

# Then, pull the years from those file names, and make sure they're unique, and numeric
list_of_years <- as.numeric(unique(substr(list_of_years, 1, 4)))

# And finds the list of relevant years we might be using
relevant_years <- c(Comparison_Year_1, Comparison_Year_2)
years_before <- c(relevant_years-1)
years_after <- c(relevant_years+1)



# Finds all the years we want that we don't have data for. LC and Meteo data only take the single years, so can do this on the 
# un-expanded list of years 

# Finds all years in relevant_years that don't occur in list_of_years. Stops if any exist.
missing_years_1 <- setdiff(relevant_years, list_of_years)
if(length(missing_years > 0)){
  stop(paste0("Process stopped. Data is missing - there is no Land Cover and Meteorological data for the years: ", 
    paste0(missing_years, collapse = ", "), ". Please change the Comparison Years to utilise the available data, or 
    find and process more Meteorological and Land Cover data."))
}

# And expands the tested list (relevant years) for those years we will actually need

if(Biodiversity_Aggregation == "mean_3"){
  relevant_years <- sort(c(relevant_years, years_before, years_after))
}

if(Biodiversity_Aggregation == "mean_2_earlier"){
  relevant_years <- sort(c(relevant_years, years_before))
}

if(Biodiversity_Aggregation == "mean_2_later"){
  relevant_years <- sort(c(relevant_years, years_after))
}


# Data import ----

# Need to find if the right dataset for the settings is already prepared
BTO_data_filename <- paste0("BTO_BBS_data_BV_", ifelse(Filter_By_Both_Visits == TRUE, "T", "F"), "_FiltbySeg_", 
  ifelse(Filter_By_Segments == TRUE, "T", "F"), "_MinSeg_", Min_Completed_Sections, "_SMonth_", min(Select_Months), 
  "-", max(Select_Months), ".rda")

# Then load the right datasets
BTO_Data <- base::readRDS(here::here("inter_data", "BTO_BBS", BTO_data_filename))


# Comparison Filter Checks 2 (post data import) ----

# Finds list of years the BTO data covers
BTO_Years <- unique(BTO_Data$year)

# Now compares those years against the expanded relevant_years list.
# Finds all years in relevant_years that don't occur in BTO_Years. Stops if any exist.
missing_years <- setdiff(relevant_years, BTO_Years)
if(length(missing_years > 0)){
  stop(paste0("Process stopped. Data is missing - there is no BTO Data for the years: ", 
    paste0(missing_years, collapse = ", "), ". Please change the Comparison Years and Biodiversity Aggregation to utilise the 
    available data."))
}

# Initial BTO Aggregation ----
# The BTO dataset in its current form also includes species data, in case it is useful here for calculating niches etc. But,
# I wish to collapse this now. So I will drop the irrelevant columns, and then extract only unique rows from whats left. 
BTO_Data$species_code <- NULL
BTO_Data$total_count <- NULL
BTO_Data$survey_pc <- NULL
BTO_Data <- unique(BTO_Data)


# First, what happens with biodiversity aggregation. Have to do each method relatively seperately.
if(Biodiversity_Aggregation == "mean_3"){

  # Only want the squares that have occurred for every relevant year. 
  BTO_Data_subset <- BTO_Data %>%
    filter(year %in% relevant_years) %>% # Filters to only the relevant years
    group_by(square) %>% # Groups by squares
    mutate(num_years = n()) %>% # Then calculates the number of rows for each group - i.e. how many entries for that square
    filter(num_years == 6) # And selects only the rows which have 6, i.e. one for each year

  # Then, want to split the relevant years to early and late
  early_years <- relevant_years[1:3]
  late_years <- relevant_years[4:6]

  # And then select by and aggregate them
  BTO_Data_Early <- BTO_Data_subset %>%
    filter(year %in% early_years) %>% # Filters to only the relevant years
    group_by(square) %>% # Groups by squares
    mutate(BioShanENS = mean(BioShanENS)) %>% # averages(means) the ENS
    mutate(observer = statsmode(observer)) %>% # averages(mode) the observer - functions is in "Useful_Functions.R"
    mutate(t1st = median(t1st)) %>% # averages(median) the start time
    filter(year == Comparison_Year_1) # Filters to only the start year


  # And again for the later dataset
  BTO_Data_Late <- BTO_Data_subset %>%
    filter(year %in% late_years) %>% # Filters to only the relevant years
    group_by(square) %>% # Groups by squares
    mutate(BioShanENS = mean(BioShanENS)) %>% # averages(means) the ENS
    mutate(observer = statsmode(observer)) %>% # averages(mode) the observer - functions is in "Useful_Functions.R"
    mutate(t1st = median(t1st)) %>% # averages(median) the start time
    filter(year == Comparison_Year_2) # Filters to only the start year


} else if(Biodiversity_Aggregation %in% c("mean_2_earlier", "mean_2_later")){

  # Only want the squares that have occurred for every relevant year. 
  BTO_Data_subset <- BTO_Data %>%
    filter(year %in% relevant_years) %>% # Filters to only the relevant years
    group_by(square) %>% # Groups by squares
    mutate(num_years = n()) %>% # Then calculates the number of rows for each group - i.e. how many entries for that square
    filter(num_years == 4) # And selects only the rows which have 4, i.e. one for each year

  # Then, want to split the relevant years to early and late
  early_years <- relevant_years[1:2]
  late_years <- relevant_years[3:4]

    # And sort out the main observer. As I can't use a mode observer, I'll use the most experienced one
    BTO_Data_Early <- BTO_Data_subset %>% # Create copy of df
      filter(year %in% early_years) %>% # Filters to only the relevant years
      group_by(square) %>% # Grouped by the square number
      # Where the observer is not the one with the highest experience, then the observer is removed - otherwise left alone
      mutate(observer = case_when(observer_experience != max(observer_experience) ~ NA,
        TRUE ~ observer)) %>%
      # Then, where NA's are present, the observer is averaged - otherwise left alone
      mutate(observer = case_when(is.na(observer) ~ as.numeric(mean(observer, na.rm = TRUE)), TRUE ~ observer)) %>%
      # Then, where for the edge cases where the observer experience is not different but the observers are, the min observer is used
      mutate(observer = if(length(unique(observer)) == 2){min(observer)} else {observer}) %>%
    mutate(BioShanENS = mean(BioShanENS)) %>% # averages(means) the ENS
    mutate(t1st = median(t1st)) %>% # averages(median) the start time
    filter(year == Comparison_Year_1) # Filters to only the start year

    # And sort out the main observer, and ENS all in one. As I can't use a mode observer, I'll use the most experienced one
    BTO_Data_Late <- BTO_Data_subset %>% # Create copy of df
      filter(year %in% late_years) %>% # Filters to only the relevant years
      group_by(square) %>% # Grouped by the square number
      # Where the observer is not the one with the highest experience, then the observer is removed - otherwise left alone
      mutate(observer = case_when(observer_experience != max(observer_experience) ~ NA,
        TRUE ~ observer)) %>%
      # Then, where NA's are present, the observer is averaged - otherwise left alone
      mutate(observer = case_when(is.na(observer) ~ as.numeric(mean(observer, na.rm = TRUE)), TRUE ~ observer)) %>%
      # Then, where for the edge cases where the observer experience is not different but the observers are, the min observer is used
      mutate(observer = if(length(unique(observer)) == 2){min(observer)} else {observer}) %>%
      mutate(BioShanENS = mean(BioShanENS)) %>% # averages(means) the ENS
      mutate(t1st = median(t1st)) %>% # averages(median) the start time
      filter(year == Comparison_Year_2) # Filters to only the start year
  
  
} else {

  # Only option left is single years, which is easy
  # Only want the squares that have occurred for every relevant year. 
  BTO_Data_subset <- BTO_Data %>%
    filter(year %in% relevant_years) %>% # Filters to only the relevant years
    group_by(square) %>% # Groups by squares
    mutate(num_years = n()) %>% # Then calculates the number of rows for each group - i.e. how many entries for that square
    filter(num_years == 2) # And selects only the rows which have 4, i.e. one for each year

  BTO_Data_Early <- BTO_Data_subset %>% # Create copy of df for the first year
    filter(year == Comparison_Year_1)

  BTO_Data_Late <- BTO_Data_subset %>% # Create copy of df for the last year
    filter(year == Comparison_Year_2)
}


