# Data Integrity Investigations

# Data Integrity Investigation 1 ----

BTO_data <- read.csv("data/BTO_BBS/BTO_BBS_bird_dataset.csv") # Reads in Breeding Bird data
BTO_survey_data <- read.csv("data/BTO_BBS/BBS_visit_dataset.csv") # Reads in Breeding Bird visit data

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

# Hang on - why are there 2 more values in the survey data compared to the unique entries?
BTO_survey_data$YearSquare_ID <- paste0(BTO_survey_data$year, "_", BTO_survey_data$square) 

Occurance_number_test2 <- data.frame(table(BTO_survey_data$YearSquare_ID))
# It seems that 2008_NY9126 and 2024_SK8255 Both had 3 visits...

Investigation_subset_survey <- BTO_survey_data[BTO_survey_data$YearSquare_ID %in% c("2008_NY9126", "2024_SK8255"),]
# It seems that 2008_NY9126 had 2 late visits, 2024_SK8255 had 2 early.

Investigation_subset_data <- BTO_data[BTO_data$YearSquare_ID %in% c("2008_NY9126", "2024_SK8255"),]
# It seems there is no impact here. No duplicate entries.

# It looks like NY9126 (2008) and SK8255 (2024) both have 3 entries in the survey data csv - they should have two, 
# one for each visit, early and late. NY9126 has two entries for Late (although one is NA for half the columns) 
# and SK8255 has two entries for Early, with a small difference between them - a different start and time.
 
# Each duplication was made by the same observer, and record the same day. I can see no duplication in the actual 
# observation dataset. 
 
# I'm assuming each one was an incorrect metadata entry, and was meant to be deleted, but was submitted instead.
 
# Solution - deleting the erroneous rows. In NY9126 I'll delete the row with NA's, in SK8255 I'll delete the one with 
# the later start time, as the earlier start time encompasses the latter anyway, if that is relevant. The kept rows 
# are also the later rows in each case, and therefore the ones I would expect to have come after he erroneous ones, 
# as a correction.
