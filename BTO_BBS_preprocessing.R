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

file_name <- paste0("BTO_BBS_data_BV_", ifelse(Filter_By_Both_Visits == TRUE, "T", "F"), "_FiltbySeg_", 
  ifelse(Filter_By_Segments == TRUE, "T", "F"), "_MinSeg_", Min_Completed_Sections, "_SMonth_", min(Select_Months), 
  "-", max(Select_Months), ".rds")

if(!file.exists(here::here("inter_data", "BTO_BBS", file_name))){

  # Packages ----
  library(dplyr)

  # Data import ----

  BTO_data <- read.csv(here::here("data", "BTO_BBS", "BTO_BBS_bird_dataset.csv")) # Reads in Breeding Bird data
  BTO_survey_data <- read.csv(here::here("data", "BTO_BBS", "BBS_visit_dataset.csv")) # Reads in Breeding Bird visit data

  # Data Integrity alterations ----

  ## Data Integrity change 1 ----
  # Need to remove a couple of rows from 'BTO_survey_data'. 

  # The first is NY9126 (2008), where there are NA's present in the time columns, e.g. t1st
  # Must wrap in an if statement to allow rerunning

  if(TRUE %in% (BTO_survey_data$year == 2008 & 
    BTO_survey_data$square == "NY9126" & 
    is.na(BTO_survey_data$t1st))) {
    BTO_survey_data <- BTO_survey_data[-which(BTO_survey_data$year == 2008 & 
      BTO_survey_data$square == "NY9126" & 
      is.na(BTO_survey_data$t1st)),]
  }


  # The second is SK8255 (2024) Early visit, where the t1st time is '710'

  if(TRUE %in% (BTO_survey_data$year == 2024 & 
      BTO_survey_data$square == "SK8255" & 
      BTO_survey_data$visit == "E" & 
      BTO_survey_data$t1st == 710)){
    BTO_survey_data <- BTO_survey_data[-which(BTO_survey_data$year == 2024 & 
      BTO_survey_data$square == "SK8255" & 
      BTO_survey_data$visit == "E" & 
      BTO_survey_data$t1st == 710),]
  }

  ## Data Integrity change 2 ----
  # Need to remove the Scilly isles as we have no land cover data there
  Scilly_squares <- c("SV9211", "SV8708")

  BTO_survey_data <- BTO_survey_data[BTO_survey_data$square %!in% Scilly_squares,]
  BTO_data <- BTO_data[BTO_data$square %!in% Scilly_squares,]



  # Square/Year dataset creation ----
  # Needed for the Meteo_and_LC_data_extraction script

  # First, check if the file exists
  if(!file.exists(here::here("inter_data", "BTO_BBS", "YearSquareMonth_dataset.rds"))){
    message("Creating YearSquareMonth dataset")
    
    # Subsets the BTO_survey_data (because its smaller) to just the years, squares, and dates, and creates a df of unique entries 
    # for these values
    YearSquareMonth_dataset <- unique(BTO_survey_data[,c("year", "square", "date")])

    # Then extract the months
    YearSquareMonth_dataset$month <- as.numeric(format(as.Date(YearSquareMonth_dataset$date, format="%Y-%m-%d"),"%m"))

    # And delete the date column
    YearSquareMonth_dataset$date <- NULL

    # Then saves them
    saveRDS(YearSquareMonth_dataset, here::here("inter_data", "BTO_BBS", "YearSquareMonth_dataset.rds"))
    rm("YearSquareMonth_dataset")
  } else {
    message("YearSquare dataset already present - skipping")
  }

  # Data Filtering - Selecting Months ----

  # Makes sure that filtering is needed first of all - ignores if all 8 months are included
  if(length(intersect(Select_Months, c(1:8))) == 8){
  } else {
    message("Starting filtering by month")
    # Plan is to find the surveys that fall outside those months, extract YearSquareVisit ID's, then omit
    
    # Then extract the months
    BTO_survey_data$month <- as.numeric(format(as.Date(BTO_survey_data$date, format="%Y-%m-%d"),"%m"))

    # Then find the visits that we want to keep
    BTO_survey_data <- BTO_survey_data[BTO_survey_data$month %in% Select_Months,]

    # Then find the ID's to keep - create a YearSquareVisit ID
    BTO_survey_data$YSV_ID <- paste0(BTO_survey_data$year, "_", BTO_survey_data$square, "_", BTO_survey_data$visit)
    
    # Then mimic the YearSquareVisit ID in the actual dataset
    BTO_data$YSV_ID <- paste0(BTO_data$year, "_", BTO_data$square, "_", BTO_data$visit)

    # Then filter the dataset
    BTO_data <- BTO_data[BTO_data$YSV_ID %in% BTO_survey_data$YSV_ID,]
    
    # Then tidy up
    BTO_data$YSV_ID <- NULL
    BTO_survey_data$YSV_ID <- NULL
    BTO_survey_data$month <- NULL
  }


  # Data Filtering - Both Visits ----

  if(Filter_By_Both_Visits == TRUE){
    # Currently, we are only looking at entries with both an early run and a late run, and the full 10 segments in each.

    # First, create an ID that links to that square for that year
    BTO_data$YearSquare_ID <- paste0(BTO_data$year, "_", BTO_data$square) 

    # Then, create a subset, run it through a unique filter, find the entries that survived twice, then select by them

    # Step 1: subset to only a few columns needed
    BTO_data_EL_test <- BTO_data[,c("YearSquare_ID", "visit")]

    # Step 2: Filter to unique
    BTO_data_EL_test_unique <- unique(BTO_data_EL_test)

    # Step 3: Find the YearSquare_ID's that appear twice
    Occurance_number <- data.frame(table(BTO_data_EL_test_unique$YearSquare_ID))

    # Step 4: Extract the YearSquare_ID's that appear twice
    Both_visits <- Occurance_number[Occurance_number$Freq == 2,]$Var1

    # Tidy up ahead of the next stage
    rm(list = c("BTO_data_EL_test", "BTO_data_EL_test_unique", "Occurance_number"))

    #length(Both_visits) # Good, 97913 - I got the same answer when playing with the data for a different purpose. 
  }

  # Data Filtering - Completed Sections ----

  # Next, we need to sort through the entries with 10 segments or not

  if(Filter_By_Segments == TRUE){
    # Step 6 - Subset for what we need analysis-wise
    BTO_data_section_test <- BTO_data[,c("YearSquare_ID", "section_1", "section_2", "section_3", "section_4", "section_5", 
      "section_6", "section_7", "section_8", "section_9", "section_10")]

    # Step 7 - Count NA's
    BTO_data_section_test$NA_count <- rowSums(is.na(BTO_data_section_test))

    # Step 8 - Extract YearSquare_ID's with too many NA's
    Too_Many_NAs <- unique(BTO_data_section_test[BTO_data_section_test$NA_count>(10-Min_Completed_Sections), "YearSquare_ID"])

    # Step 9: Filter the dataset to exclude those YearSquares
    `%!in%` = Negate(`%in%`) 
    Enough_Segments <- unique(BTO_data_section_test$YearSquare_ID)[unique(BTO_data_section_test$YearSquare_ID) %!in% Too_Many_NAs]

    # Tidying up 
    rm(list = c("BTO_data_section_test", "Too_Many_NAs"))
  }

  # Step 10: Filter the main and survey dataset to these YearSquare ID's 

  BTO_data_filtered <- BTO_data

  if(Filter_By_Both_Visits == TRUE){
    BTO_data_filtered <- BTO_data_filtered[BTO_data_filtered$YearSquare_ID %in% Both_visits,]
  }
  if(Filter_By_Segments == TRUE){
    BTO_data_filtered <- BTO_data_filtered[BTO_data_filtered$YearSquare_ID %in% Enough_Segments,]
  }

  # First, create the YearSquare ID for the survey data
  BTO_survey_data$YearSquare_ID <- paste0(BTO_survey_data$year, "_", BTO_survey_data$square) 

  # Then, filter accordingly
  # First, new df is created
  BTO_survey_data_filtered <- BTO_survey_data

  # Then filtered to make sure both visits are there
  if(Filter_By_Both_Visits == TRUE){
    BTO_survey_data_filtered <- BTO_survey_data_filtered[BTO_survey_data_filtered$YearSquare_ID %in% Both_visits,]
  }

  # Then filtered to make sure the correct number of segments are there
  if(Filter_By_Segments == TRUE){
    BTO_survey_data_filtered <- BTO_survey_data_filtered[BTO_survey_data_filtered$YearSquare_ID %in% Enough_Segments,]
  }




  # Condensing the dataset ----


  # Consolidating BBS Data - total counts and extrapolated total counts.
  BTO_data_filtered$total_count <- rowSums(BTO_data_filtered[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)
  #BTO_data$total_count_extrapolated <- rowMeans(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)*10

  # Consolidating distance bands - total count across all bands is the key
  BTO_totals <- BTO_data_filtered %>%
    group_by(YearSquare_ID, year, square, visit, species_code) %>%
    summarise(total_count = sum(total_count))
  names(BTO_totals) <- c("YearSquare_ID", "year", "square", "visit", "species_code", "total_count")

  # Consolidating Early/Late visits - highest value for each species used - using the max between both runs for each species. question
  BTO_base_data <- BTO_totals %>%
    group_by(YearSquare_ID, year, square, species_code) %>%
    summarise(total_count = max(total_count))

  # Calculating the Shanon Diversity of the dataset ----
  BTO_Diversity_Data <- BTO_base_data %>%
    group_by(YearSquare_ID) %>% # Creates a sub-group for each PLAN_NO
    mutate(survey_pc = total_count/sum(total_count)) %>%  # Calculates species proportion of all birds seen
    mutate(BioShanENS = exp(-sum(survey_pc * base::log(survey_pc))))  # Calculates Shannon ENS in that group


  # Subsetting the survey info dataset - observers ----

  # First, to find the number of observers.
  BTO_survey_data_filtered <- BTO_survey_data_filtered %>%
    group_by(YearSquare_ID) %>%
    mutate(num_observers = length(unique(observer)))

  # Ok, its only a tiny number of surveys which have multiple observers. 184 out of 155590 surveys.
  # for each observer, there will likely be one with more experience. We will set them as the main surveyor. 
  BTO_survey_data_filtered <- BTO_survey_data_filtered %>%
    group_by(observer) %>% # First, group by observer
    mutate(observer_experience = n()) # Then, count number of observations

  # With those observation numbers, we can now do a replacement
  # A janky replacement, but it works
  YS_ID_diffObs <- unique(BTO_survey_data_filtered[BTO_survey_data_filtered$num_observers > 1,]$YearSquare_ID)

  if(length(YS_ID_diffObs)>0){

    # Loop through each
    for(i in 1:length(YS_ID_diffObs)){

      # Find the YS_ID in question
      YS_ID_in_question <- YS_ID_diffObs[i]

      # Filter by the entries
      df_subset <- BTO_survey_data_filtered[BTO_survey_data_filtered$YearSquare_ID == YS_ID_in_question,]

      # Check if the experiences match - if they do, assign the first observer as the observer
      if(df_subset$observer_experience[1] == df_subset$observer_experience[2]){
        BTO_survey_data_filtered[BTO_survey_data_filtered$YearSquare_ID == YS_ID_in_question, "observer"] <- df_subset$observer[1]
      } else {
        # If they don't, then find the one with the highest experience
        max_experience <- max(df_subset$observer_experience)

        # Then find the observer ID that correlates 
        experienced_observer <- df_subset[df_subset$observer_experience == max_experience, "observer"]

        # And assign
        BTO_survey_data_filtered[BTO_survey_data_filtered$YearSquare_ID == YS_ID_in_question, "observer"] <- experienced_observer
        BTO_survey_data_filtered[BTO_survey_data_filtered$YearSquare_ID == YS_ID_in_question, "observer_experience"] <- max_experience

      }
    }
  }

  # Subsetting the survey info dataset - start time ----

  # Only thing left is start time. Going to take the earliest t1 time. 
  BTO_survey_data_filtered <- BTO_survey_data_filtered %>%
    select(YearSquare_ID, observer, observer_experience, t1st) %>%
    group_by(YearSquare_ID, observer, observer_experience) %>%
    mutate(t1st = min(t1st)) %>%
    unique()


  # Merging datasets ----

  BTO_Combined_Data <- left_join(BTO_Diversity_Data, BTO_survey_data_filtered, by = "YearSquare_ID")

  # Saving datasets ----
    
  saveRDS(BTO_Combined_Data, here::here("inter_data", "BTO_BBS", file_name))

  rm(BTO_base_data, BTO_Combined_Data, BTO_data, BTO_data_filtered, BTO_Diversity_Data, BTO_survey_data, BTO_survey_data_filtered,
    BTO_totals, df_subset, experienced_observer, Both_visits, Enough_Segments, file_name, max_experience, YS_ID_diffObs,
    YS_ID_in_question, Scilly_squares)

} else {
  message("BTO BBS Dataset already processed with these settings - skipping")
}