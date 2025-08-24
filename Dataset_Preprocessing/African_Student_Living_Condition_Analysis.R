# DATA PREPROCESSING
# uploading the datasheet 
dataset <- read.csv("Survey On African Students Living Conditions in LPU.csv")

# Changing or Giving concise variable names for each column/Attribute 
colnames(dataset) <- c('Timestamp', 'Full Name', 'Major/Course', 'Gender', 'Nationality', 'Current Residence', 'Area Of Residence', 'Rent Expenses(INR)/month', 'Rent Satisfaction', 'Utilities Expenses(INR)/month', 'Utilities Satisfaction', 'Transport Expenses(INR)/month', 'Transport Satisfaction', 'Meal Expenses(INR)/month', 'Meal Satisfaction', 'FRRO Related Issues(Satisfied)', 'Financial Support Channels', 'Financial Management', 'Healthcare Expenses', 'Emergency Budget Handling', 'Remarks(Helpfulness)')

# EXPLORATION OF DATASET
# Loading tidyverse libraries (such as dplyr, forcats, readr, ggplot2, tibble, lubridate, purr, tidyr)
library(tidyverse)

# Displaying the dataset 
View(dataset)
print(dataset)

# Summarizing the dataset
summary(dataset)
glimpse(dataset)
head(dataset)

# Handling Missing values
#   checking for missing values in the dataset
sapply(dataset, is.na)
which(is.na(dataset))

# Handling duplicate Data
#   checking for duplicated in the dataset
duplicated(dataset)
which(duplicated(dataset))

# CLEANING AND PREPARING OUR DATA
#   Handling duplicated Data in the 'Full Name' column
duplicates <- dataset %>%
  filter(duplicated(`Full Name`) | duplicated(`Full Name`, fromLast = TRUE))

# View the duplicate rows
view(duplicates)

# Count occurrences of each 'Full Name'
name_counts <- dataset %>%
  count(`Full Name`, name = "Occurrences")

# View the counts
view(name_counts)

# Remove duplicates based on 'Full Name'
dataset <- dataset %>%
  distinct(`Full Name`, .keep_all = TRUE)

# Check for duplicates in the 'Full Name' column
any_duplicates <- any(duplicated(dataset$`Full Name`))

# Handling the Timestamp column
dataset$Timestamp <- sub(" .*", "", dataset$Timestamp)

# Handling categorical data
dataset$Gender <- factor(dataset$Gender,
                         levels = c('Male', 'Female'),
                         label = c('M', 'F'))

# Ensuring similar names across the column Nationality
#   Define a mapping of old data to new data
nationality_mapping <- c(
  'Ghana 🇬🇭' = 'Ghana',
  'Rwanda 🇷🇼' = 'Rwanda',
  'Tanzania 🇹🇿' = 'Tanzania',
  'Ivory Coast 🇨🇮' = 'Ivory Coast',
  'Cameroon 🇨🇲' = 'Cameroon',
  'Liberia 🇱🇷' = 'Liberia',
  'Nigeria 🇳🇬' = 'Nigeria',
  'Mali 🇲🇱' = 'Mali',
  'Togo 🇹🇬' = 'Togo',
  'Benin 🇧🇯' = 'Benin',
  'South Africa🇿🇦' = 'South Africa',
  'Zimbabwe 🇿🇼' = 'Zimbabwe',
  'Zimbabwe🇿🇼' = 'Zimbabwe',
  'Sudan🇸🇩' = 'Sudan',
  'Others' = 'Others'
)

# Replace values in the 'Nationality' column
dataset <- dataset %>%
  mutate(Nationality = recode(Nationality, !!!nationality_mapping))

# Ensuring similar names along the column Major/Column
#   Convert to Lowercase
dataset$`Major/Course` <- tolower(dataset$`Major/Course`)

# Remove Leading and Trailing Whitespace
dataset$`Major/Course` <- trimws(dataset$`Major/Course`)

# Standardize Course Names
#  function to replace similar course names with a standardized name
standardize_course <- function(course_name) {
  # Define keywords or patterns to match
  bba_keywords <- c("bba", "bachelor of business administration")
  bhmct_keywords <- c("bhmct", "hotel management")
  sociology_keywords <- c("sociology", "ba hons in sociology")
  BA_LLB_keywords <- c("ba llb", "ba,llb")
  bca_keywords <- c("bca", "bca computer applications", "computer application", "computer applications")
  BSc_IT_keywords <- c("bscit", "bsc it", "b.s.c it", "b.sc it")
  
  # Check for matches and replace with standardized names
  if (any(grepl(paste(bba_keywords, collapse = "|"), course_name))) {
    return("BBA")
  } else if (any(grepl(paste(bhmct_keywords, collapse = "|"), course_name))) {
    return("BHMCT")
  } else if (any(grepl(paste(sociology_keywords, collapse = "|"), course_name))) {
    return("Sociology")
  } else if (any(grepl(paste(BA_LLB_keywords, collapse = "|"), course_name))) {
    return("BA LLB")
  } else if (any(grepl(paste(bca_keywords, collapse = "|"), course_name))) {
    return("BCA")
  } else if (any(grepl(paste(BSc_IT_keywords, collapse = "|"), course_name))) {
    return("Bsc IT")
  } 
  # Add more conditions for other course name variations
  else if (grepl("bba it", course_name)) {
    return("BBA IT")
  } else if (grepl("ba hons in sociology", course_name)) {
    return("BA Soc")
  } else if (grepl("msc.it", course_name)) {
    return("Msc IT")
  } else if (grepl("compurcomputer science and engineering", course_name)) {
    return("b.tech cse")
  } else if (grepl("mlt", course_name)) {
    return("Bsc MLT")
  } else if (grepl("b.pharm", course_name)) {
    return("b.pharmacy")
  } else if (grepl("bba", course_name)) {
    return("BBA")
  } else if (grepl("ee", course_name)) {
    return("Electrical engineering")
  } else if (grepl("bscie economics", course_name)) {
    return("Bsc Economics")
  }
  
  # If no match found, return the original course name
  return(course_name)
}

# Apply the function to the Major/Course column
dataset$`Major/Course` <- sapply(dataset$`Major/Course`, standardize_course)

# Working on the column Expenses
#   Expense columns
expense_columns <- c('Rent Expenses(INR)/month', 'Utilities Expenses(INR)/month', 'Transport Expenses(INR)/month', 'Meal Expenses(INR)/month')

# Remove "/INR" from expense columns
dataset <- dataset %>%
  mutate(across(all_of(expense_columns), ~gsub("/INR", "", .x)))

# Working on the Column Satisfaction
#   Columns to consider
satisfaction_columns <- c('Rent Satisfaction', 'Utilities Satisfaction', 'Transport Satisfaction', 'Meal Satisfaction')

# Installing and Loading matrixStats
install.packages("matrixStats")
library("matrixStats")

# Function to calculate mode
row_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Create a new column 'Overall Satisfaction' with the mode value
dataset <- dataset %>%
  mutate(Overall_Satisfaction = apply(select(., all_of(satisfaction_columns)), 1, row_mode))

# Optionally, you can remove the individual satisfaction columns if needed
dataset <- dataset %>%
  select(-all_of(satisfaction_columns))

# Move the specified column to the desired position
# Specify the desired column order
desired_column_order <- c(
  "Timestamp", "Full Name", "Major/Course", "Gender", "Nationality",
  "Current Residence", "Area Of Residence", "Rent Expenses(INR)/month",
  "Rent Satisfaction", "Utilities Expenses(INR)/month", "Utilities Satisfaction",
  "Transport Expenses(INR)/month", "Transport Satisfaction", "Meal Expenses(INR)/month",
  "Meal Satisfaction", "Overall_Satisfaction", "FRRO Related Issues(Satisfied)",
  "Financial Support Channels", "Financial Management", "Healthcare Expenses",
  "Emergency Budget Handling", "Remarks(Helpfulness)"
)

# Reorder the dataset columns
dataset <- dataset %>%
  select(all_of(desired_column_order))

# Replace semicolons with commas in the 'Financial Support Channels' column
dataset <- dataset %>%
  mutate(`Financial Support Channels` = str_replace_all(`Financial Support Channels`, ";", ","))

# Replace semicolons with commas in the 'Financial Management' column
dataset <- dataset %>%
  mutate(`Financial Management` = str_replace_all(`Financial Management`, ";", ","))

# Downloading my newly prepared dataset and saving it
      write.csv(dataset, "African_Student_Living_Condition_Analysis_Dataset.csv")