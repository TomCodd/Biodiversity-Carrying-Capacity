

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

# Generates the raw file name - this also serves as an identifier to reduce re-proessing
raw_file_name <- paste0(Comparison_Year_1, "-", Comparison_Year_2, "_RawMRData_Months", min(Select_Months), "-", 
  max(Select_Months), "_BV-", if(Filter_By_Both_Visits == TRUE){"T"} else {"F"}, "_BSeg-", 
  if(Filter_By_Segments == TRUE){"T"} else {"F"}, "_MinSeg-", Min_Completed_Sections, "_", Buffer_size, 
  "mBuff_TempAgg-", Early_Late_Temp_Aggregation, "_BioAgg-", Biodiversity_Aggregation, ".rds")

# Checks if that file exists - if it doesn't, runs the creation code
if(!file.exists(here::here("inter_data", "raw_model_ready_data", raw_file_name))){
  message("New model parameters - generating model-ready data now")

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
  missing_years <- setdiff(relevant_years, list_of_years)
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
    "-", max(Select_Months), ".rds")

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

  # BTO Aggregation ----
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

  # Then, extract the relevant squares. All squares match across all years, so any dataset will do
  BTO_Data_squares <- BTO_Data_Late$square

  # And combine after a rename
  # First, rename
  colnames(BTO_Data_Late) <- paste0(colnames(BTO_Data_Late), "_Late")

  # And Combine
  Combined_BTO_Data <- left_join(BTO_Data_Early, BTO_Data_Late, join_by(square == square_Late))


  # MeteoLC Import & Calculation ----
  # Import the MeteoLC data
  Early_LCMet_Data <- readRDS(here::here("inter_data", "combined_location_datasets", paste0(Comparison_Year_1, "_Met_LC_data_", 
    Buffer_size, "m_", Early_Late_Temp_Aggregation, "_temp.rds")))

  Late_LCMet_Data <- readRDS(here::here("inter_data", "combined_location_datasets", paste0(Comparison_Year_2, "_Met_LC_data_", 
    Buffer_size, "m_", Early_Late_Temp_Aggregation, "_temp.rds")))

  # Then remove the unneccessary geometry columns
  Early_LCMet_Data$geometry <- NULL
  Late_LCMet_Data$geometry <- NULL

  # And extract only the relevant rows
  Early_LCMet_Data <- Early_LCMet_Data[Early_LCMet_Data$PLAN_NO %in% BTO_Data_squares,]
  Late_LCMet_Data <- Late_LCMet_Data[Late_LCMet_Data$PLAN_NO %in% BTO_Data_squares,]

  # Combine into a wide df
  # First, rename
  colnames(Late_LCMet_Data) <- paste0(colnames(Late_LCMet_Data), "_Late")

  # And Combine
  Combined_LCMet_Data <- left_join(Early_LCMet_Data, Late_LCMet_Data, join_by(PLAN_NO == PLAN_NO_Late))

  # Classes: 1 = Wood, 2 = wet, 3 = grass, 4 = crop, 5 = urban, 6 = water, 7 = barren
  # Yacob only calculated and used the first five classes, and the ENS of land covers
  Combined_LCMet_Data$delta_pos_wood <- Combined_LCMet_Data$percentage_1_Late - Combined_LCMet_Data$percentage_1
  Combined_LCMet_Data$delta_pos_wet <- Combined_LCMet_Data$percentage_2_Late - Combined_LCMet_Data$percentage_2
  Combined_LCMet_Data$delta_pos_grass <- Combined_LCMet_Data$percentage_3_Late - Combined_LCMet_Data$percentage_3
  Combined_LCMet_Data$delta_pos_crop <- Combined_LCMet_Data$percentage_4_Late - Combined_LCMet_Data$percentage_4
  Combined_LCMet_Data$delta_pos_urban <- Combined_LCMet_Data$percentage_5_Late - Combined_LCMet_Data$percentage_5
  Combined_LCMet_Data$delta_pos_LC_ShanDiv <- Combined_LCMet_Data$LCShanDiv_Late - Combined_LCMet_Data$LCShanDiv
  Combined_LCMet_Data$delta_pos_LC_ShanENS <- Combined_LCMet_Data$LCShanENS_Late - Combined_LCMet_Data$LCShanENS

  Combined_LCMet_Data$delta_neg_wood <- Combined_LCMet_Data$delta_pos_wood
  Combined_LCMet_Data$delta_neg_wet <- Combined_LCMet_Data$delta_pos_wet
  Combined_LCMet_Data$delta_neg_grass <- Combined_LCMet_Data$delta_pos_grass
  Combined_LCMet_Data$delta_neg_crop <- Combined_LCMet_Data$delta_pos_crop
  Combined_LCMet_Data$delta_neg_urban <- Combined_LCMet_Data$delta_pos_urban
  Combined_LCMet_Data$delta_neg_LC_ShanDiv <- Combined_LCMet_Data$delta_pos_LC_ShanDiv
  Combined_LCMet_Data$delta_neg_LC_ShanENS <- Combined_LCMet_Data$delta_pos_LC_ShanENS

  # Then, the changes to positive and negative. 
  # If the delta_pos values are negative, then they should be changed to 0. 
  # If the delta_neg values are positive, they should be changed to 0.
  # If the delta_neg values are negative, they should be changed to positive.
  # And repeat for each class, and the LC diversities

  Combined_LCMet_Data_modelready <- Combined_LCMet_Data %>%
    mutate(delta_pos_wood = case_when(delta_pos_wood < 0 ~ 0,
      TRUE ~ delta_pos_wood)) %>%
    mutate(delta_neg_wood = case_when(delta_neg_wood > 0 ~ 0,
      TRUE ~ delta_neg_wood)) %>%
    mutate(delta_neg_wood = case_when(delta_neg_wood < 0 ~ -1*delta_neg_wood,
      TRUE ~ delta_neg_wood)) %>%
    mutate(delta_pos_wet = case_when(delta_pos_wet < 0 ~ 0,
      TRUE ~ delta_pos_wet)) %>%
    mutate(delta_neg_wet = case_when(delta_neg_wet > 0 ~ 0,
      TRUE ~ delta_neg_wet)) %>%
    mutate(delta_neg_wet = case_when(delta_neg_wet < 0 ~ -1*delta_neg_wet,
      TRUE ~ delta_neg_wet)) %>%
    mutate(delta_pos_grass = case_when(delta_pos_grass < 0 ~ 0,
      TRUE ~ delta_pos_grass)) %>%
    mutate(delta_neg_grass = case_when(delta_neg_grass > 0 ~ 0,
      TRUE ~ delta_neg_grass)) %>%
    mutate(delta_neg_grass = case_when(delta_neg_grass < 0 ~ -1*delta_neg_grass,
      TRUE ~ delta_neg_grass)) %>%
    mutate(delta_pos_crop = case_when(delta_pos_crop < 0 ~ 0,
      TRUE ~ delta_pos_crop)) %>%
    mutate(delta_neg_crop = case_when(delta_neg_crop > 0 ~ 0,
      TRUE ~ delta_neg_crop)) %>%
    mutate(delta_neg_crop = case_when(delta_neg_crop < 0 ~ -1*delta_neg_crop,
      TRUE ~ delta_neg_crop)) %>%
    mutate(delta_pos_urban = case_when(delta_pos_urban < 0 ~ 0,
      TRUE ~ delta_pos_urban)) %>%
    mutate(delta_neg_urban = case_when(delta_neg_urban > 0 ~ 0,
      TRUE ~ delta_neg_urban)) %>%
    mutate(delta_neg_urban = case_when(delta_neg_urban < 0 ~ -1*delta_neg_urban,
      TRUE ~ delta_neg_urban)) %>%
    mutate(delta_pos_LC_ShanDiv = case_when(delta_pos_LC_ShanDiv < 0 ~ 0,
      TRUE ~ delta_pos_LC_ShanDiv)) %>%
    mutate(delta_neg_LC_ShanDiv = case_when(delta_neg_LC_ShanDiv > 0 ~ 0,
      TRUE ~ delta_neg_LC_ShanDiv)) %>%
    mutate(delta_neg_LC_ShanDiv = case_when(delta_neg_LC_ShanDiv < 0 ~ -1*delta_neg_LC_ShanDiv,
      TRUE ~ delta_neg_LC_ShanDiv)) %>%
    mutate(delta_pos_LC_ShanENS = case_when(delta_pos_LC_ShanENS < 0 ~ 0,
      TRUE ~ delta_pos_LC_ShanENS)) %>%
    mutate(delta_neg_LC_ShanENS = case_when(delta_neg_LC_ShanENS > 0 ~ 0,
      TRUE ~ delta_neg_LC_ShanENS)) %>%
    mutate(delta_neg_LC_ShanENS = case_when(delta_neg_LC_ShanENS < 0 ~ -1*delta_neg_LC_ShanENS,
      TRUE ~ delta_neg_LC_ShanENS))

  # Merge MeteoLC with BTO Data ----
  # First, to weed out the squares present in the BTO data we don't have LC/Meteo data for
  Combined_BTO_Data <- Combined_BTO_Data[Combined_BTO_Data$square %in% Combined_LCMet_Data$PLAN_NO,]

  ModelReady_Data <- left_join(Combined_LCMet_Data_modelready, Combined_BTO_Data, join_by(PLAN_NO == square))

  # Need to make sure there isn't an NA's in time
  ModelReady_Data[is.na(ModelReady_Data$t1st_Late), "t1st_Late"] <- 0700

  # Need to scale the Observer_ID, we can't have the observer ID higher than the number of observers for the model
  Observers <- unique(ModelReady_Data$observer_Late)
  Observers_convert <- data.frame("Observer_ID" = 1:length(Observers), "observers" = Observers)

  ModelReady_Data <- left_join(ModelReady_Data, Observers_convert, join_by(observer_Late == observers))

  saveRDS(ModelReady_Data, here::here("inter_data", "raw_model_ready_data", raw_file_name))


} else {
  message("previously used model parameters - loading model-ready data now")
  ModelReady_Data <- readRDS(here::here("inter_data", "raw_model_ready_data", raw_file_name))
}

subsetted_file_name <- paste0(Comparison_Year_1, "-", Comparison_Year_2, "_MRData_Months", min(Select_Months), "-", 
  max(Select_Months), "_BV-", if(Filter_By_Both_Visits == TRUE){"T"} else {"F"}, "_BSeg-", 
  if(Filter_By_Segments == TRUE){"T"} else {"F"}, "_MinSeg-", Min_Completed_Sections, "_", Buffer_size, 
  "mBuff_TempAgg-", Early_Late_Temp_Aggregation, "_BioAgg-", Biodiversity_Aggregation, ".rds")

if(!file.exists(here::here("inter_data", "subsetted_model_ready_data", subsetted_file_name))){
  message("New model parameters - generating model input data now")

  model_data_list <- list(
    # Final Effective Number of Species
    "q1_t2" = ModelReady_Data$BioShanENS_Late,

    # Number of samples
    N = nrow(ModelReady_Data),

    # Classes: 1 = Wood, 2 = wet, 3 = grass, 4 = crop, 5 = urban, 6 = water, 7 = barren
    # Original Land Cover proportions
    "urban_t1" = ModelReady_Data$percentage_5,
    "forest_t1" = ModelReady_Data$percentage_1, 
    "grass_t1" = ModelReady_Data$percentage_3, 
    "crop_t1" = ModelReady_Data$percentage_4, 
    "wet_t1" = ModelReady_Data$percentage_2, 
    "lc_q1_t1" = ModelReady_Data$LCShanENS,

    # New Land Cover proportions
    "urban_t2" = ModelReady_Data$percentage_5_Late,
    "forest_t2" = ModelReady_Data$percentage_1_Late, 
    "grass_t2" = ModelReady_Data$percentage_3_Late, 
    "crop_t2" = ModelReady_Data$percentage_4_Late, 
    "wet_t2" = ModelReady_Data$percentage_2_Late, 
    "lc_q1_t2" = ModelReady_Data$LCShanENS_Late,

    # Original Land Cover proportions squared
    "urban_squared_t1" = ModelReady_Data$LC_pc_sq_5,
    "forest_squared_t1" = ModelReady_Data$LC_pc_sq_1, 
    "grass_squared_t1" = ModelReady_Data$LC_pc_sq_3, 
    "crop_squared_t1" = ModelReady_Data$LC_pc_sq_4, 
    "wet_squared_t1" = ModelReady_Data$LC_pc_sq_2, 
    "lc_q1_squared_t1" = ModelReady_Data$LC_ENS_sq,

    # New Land Cover proportions squared
    "urban_squared_t2" = ModelReady_Data$LC_pc_sq_5_Late,
    "forest_squared_t2" = ModelReady_Data$LC_pc_sq_1_Late, 
    "grass_squared_t2" = ModelReady_Data$LC_pc_sq_3_Late, 
    "crop_squared_t2" = ModelReady_Data$LC_pc_sq_4_Late, 
    "wet_squared_t2" = ModelReady_Data$LC_pc_sq_2_Late, 
    "lc_q1_squared_t2" = ModelReady_Data$LC_ENS_sq_Late,

    # Land Cover Change Variables
    "delta_pos_forest" = ModelReady_Data$delta_pos_wood, 
    "delta_pos_crop" = ModelReady_Data$delta_pos_crop, 
    "delta_pos_grass" = ModelReady_Data$delta_pos_grass, 
    "delta_pos_wet" = ModelReady_Data$delta_pos_wet, 
    "delta_pos_urban" = ModelReady_Data$delta_pos_urban, 
    "delta_pos_lc_q1" = ModelReady_Data$delta_pos_LC_ShanENS,
    "delta_neg_forest" = ModelReady_Data$delta_neg_wood, 
    "delta_neg_crop" = ModelReady_Data$delta_neg_crop, 
    "delta_neg_grass" = ModelReady_Data$delta_neg_grass,
    "delta_neg_wet" = ModelReady_Data$delta_neg_wet, 
    "delta_neg_urban" = ModelReady_Data$delta_neg_urban, # Yacob doesn't include...
    "delta_neg_lc_q1" = ModelReady_Data$delta_neg_LC_ShanENS, 

    # Total number of different routes - same as the number of squares for this
    R = nrow(ModelReady_Data),

    # Route (square) Identifier
    "routeID" = ModelReady_Data$PLAN_NO,
    
    # Number of unique observers for t2
    "O" = length(unique(ModelReady_Data$observer_Late)),

    # And the observer ID's for t2
    "observerID" = as.numeric(ModelReady_Data$Observer_ID), 

    # The t2 start times
    "time" = ModelReady_Data$t1st_Late,

    # The t2 temperatures, normal and squares
    "temp_t2" = ModelReady_Data$mean_temp_Late,
    "temp_squared_t2" = ModelReady_Data$mean_t_sq_Late
  )

  # And save the data
  saveRDS(model_data_list, here::here("inter_data", "subsetted_model_ready_data", subsetted_file_name))
} else {
  message("previously used model parameters - model input data already generated")
}
