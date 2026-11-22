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

if(!exists("Comparison_Years")){
  Comparison_Years <- c(2017, 2024)
}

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
  Enough_Segments <- unique(BTO_data_section_test$YearSquare_ID)[unique(BTO_data_section_test$YearSquare_ID) %!in% Too_Many_NAs]

  # Tidying up 
  rm(list = c("BTO_data_section_test", "Too_Many_NAs"))
}

# Step 10: Filter the main dataset to these YearSquare ID's 

BTO_data_filtered <- BTO_data

if(Filter_By_Both_Visits == TRUE){
  BTO_data_filtered <- BTO_data_filtered[BTO_data_filtered$YearSquare_ID %in% Both_visits,]
}
if(Filter_By_Segments == TRUE){
  BTO_data_filtered <- BTO_data_filtered[BTO_data_filtered$YearSquare_ID %in% Enough_Segments,]
}


# Condensing the dataset ----


# Consolidating BBS Data - total counts and extrapolated total counts.
BTO_data_filtered$total_count <- rowSums(BTO_data_filtered[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)
#BTO_data$total_count_extrapolated <- rowMeans(BTO_data[,c("section_1", "section_2", "section_3", "section_4", "section_5", "section_6", "section_7", "section_8", "section_9", "section_10")], na.rm = T)*10

# Consolidating distance bands - total count across all bands is the key
BTO_totals <- aggregate(BTO_data_filtered$total_count, list(BTO_data_filtered$YearSquare_ID, BTO_data_filtered$year, BTO_data_filtered$square, BTO_data_filtered$visit, BTO_data_filtered$species_code), FUN=sum)
names(BTO_totals) <- c("YearSquare_ID", "year", "square", "visit", "species_code", "total_count")

# Consolidating Early/Late visits - highest value for each species used - using the max between both runs for each species. question
BTO_base_data <- aggregate(BTO_totals$total_count, list(BTO_totals$YearSquare_ID, BTO_totals$year, BTO_totals$square, BTO_totals$species_code), FUN=max)
names(BTO_base_data) <- c("YearSquare_ID", "year", "square", "species_code", "total_count")

# Examining Yacobs script - 1.0_import_&_subset_USBBS.R

# https://www.sciencebase.gov/catalog/item/6a0b0b0ab66b0188da36aedd
# Looks like the data going in "usbbs.data" from "USBBS_data/diversity_data/USBBS_subset.rda", has the following: 

# RouteDataID     - Got to assume an actual unique identifier
# CountryNum      - Identifies the country - 840 for US, 124 for Canada, I believe
# StateNum        - Identifies the state
# Route           - Identifies the route within that state - only unique within the state.
# RPID            - When this is equal to 1, the official BBS sampling protocol was used. 
# Year            - Year of Survey
# AOU             - Bird Species ID
# Count10         - Cumulative count from the first 10 stops, about 0.5 miles between each stop
# Count20         - Cumulative count between stops 11 and 20, about 0.5 miles between each stop
# Count30         - Cumulative count between stops 21 and 30, about 0.5 miles between each stop
# Count40         - Cumulative count between stops 30 and 40, about 0.5 miles between each stop
# Count50         - Cumulative count between stops 41 and 50, about 0.5 miles between each stop
# StopTotal       - I believe this is the number of the stops the bird was observed at
# SpeciesTotal    - Cumulative count across all stops, about 0.5 miles between each stop

#test_examination <- read.csv("/Users/tomcodd/Downloads/50-StopData/Fifty1.csv")
#load("/Users/tomcodd/Documents/GitHub/USBBS_Biodiversity_LandCover_Delays/USBBS_data/diversity_data/USBBS_subset.rda")
#examin_1 <- test_examination[test_examination$RouteDataID == 6167376 & test_examination$AOU == 1940,]
#examin_2 <- usbbs.data[usbbs.data$RouteDataID == as.double(6167376) & usbbs.data$AOU == 1940,]



#data_name <- load("/Users/tomcodd/Documents/GitHub/USBBS_Biodiversity_LandCover_Delays/USBBS_data/diversity_data/2years_x_timepoint/USBBS_years_subset.rda")

# So, it looks like Yacob is identifying the routes and years that are present in every year for 2000, 2001, 2002, 
# 2015, 2016, 2017 (x_3_years) and 2000, 2001, 2015, 2016 (x_2_years) - so the year and one each side, and the preceeding year,
# whichever you want to use. The output is the counts subset down for that selection.

# Both datasets saved appear to by the x_3_years version. I'm also not currently seeing where the shoulder years play a part at all.
# I'll proceed with just the main years. 

#name <- load("/Users/tomcodd/Documents/GitHub/USBBS_Biodiversity_LandCover_Delays/USBBS_data/diversity_data/3years_x_timepoint/USBBS_years_subset.rda")
#three_year_data <- usbbs.data
#name <- load("/Users/tomcodd/Documents/GitHub/USBBS_Biodiversity_LandCover_Delays/USBBS_data/diversity_data/2years_x_timepoint/USBBS_years_subset.rda")
#two_year_data <- usbbs.data

# yeah - the only difference is two year data has more entries, as you'd expect from the more forgiving filtering requirements.

load("/Users/tomcodd/Documents/GitHub/USBBS_Biodiversity_LandCover_Delays/USBBS_data/model_ready_data/3years_x_timepoint/data_mean_segment_500.rda")
