# DATA VISUALIZATION 
# Loading our preprocessed dataset or csv for the appropriate visualizations
dataset <- read.csv("African_Student_Living_Condition_Analysis_Dataset.csv")
View(dataset)

# Load necessary libraries
library(tidyverse)

# Financial Management Strategies
# visualizations (e.g., bar charts) depicting financial management strategies employed by students.

# Extract the column for financial management strategies
financial_management <- dataset$`Financial Management`

# Count the frequency of each strategy
strategy_frequency <- table(financial_management)

# Create the bar chart
barplot(strategy_frequency, main = "Financial Management Strategies Employed by Students",
        xlab = "Financial Management Strategies", ylab = "Frequency/Proportion",
        col = "skyblue", ylim = c(0, max(strategy_frequency) + 2))


# Load required libraries
library(ggplot2)

# Create a density plot with different color gradient for each category
ggplot(dataset, aes(x = `Financial Management`, fill = `Financial Management`)) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = rainbow(length(unique(dataset$`Financial Management`)))) +
  labs(
    title = "Financial Management Strategies Employed by Students",
    x = "Financial Management Strategies",
    y = "Frequency/Proportion"
  )


# Sample data
rent_expenses <- c(
  "5000-10000", "5000-10000", "5000-10000", "10000-20000", "10000-20000",
  "5000-10000", "5000-10000", "5000-10000", "5000-10000", "5000-10000",
  "10000-20000", "10000-20000", "5000-10000", "5000-10000", "5000-10000",
  "10000-20000", "10000-20000", "5000-10000", "10000-20000", "5000-10000",
  "10000-20000", "10000-20000", "10000-20000", "10000-20000", "5000-10000",
  "5000-10000", "5000-10000", "5000-10000", "10000-20000", "5000-10000",
  "5000-10000", "5000-10000", "5000-10000", "5000-10000", "10000-20000",
  "5000-10000", "10000-20000", "10000-20000", "5000-10000", "10000-20000",
  "10000-20000", "5000-10000", "10000-20000", "5000-10000", "5000-10000",
  "5000-10000", "10000-20000", "10000-20000"
)

# Calculate frequencies for each category
freq_5000_10000 <- sum(rent_expenses == "5000-10000")
freq_10000_20000 <- sum(rent_expenses == "10000-20000")
freq_ge_25000 <- sum(grepl(">=25000", rent_expenses))  # Using grepl to match the category >=25000

# Create a data frame for the frequencies
freq_df <- data.frame(
  Category = c("5000-10000", "10000-20000", ">=25000"),
  Frequency = c(freq_5000_10000, freq_10000_20000, freq_ge_25000)
)

# Plot histogram
barplot(freq_df$Frequency, names.arg = freq_df$Category, 
        main = "Rent Expenses Distribution", xlab = "Rent Expenses (INR/month)",
        ylab = "Frequency", col = "skyblue")


# Sample data
utilities_expenses <- c(
  "1500-2000", "1500-2000", ">=2500", "1500-2000", "1500-2000",
  "1500-2000", "500-1000", "1500-2000", "1500-2000", ">=2500",
  "1500-2000", ">=2500", ">=2500", ">=2500", "500-1000", "1500-2000",
  ">=2500", "500-1000", "1500-2000", "1500-2000", "1500-2000",
  "500-1000", ">=2500", "500-1000", "1500-2000", "500-1000",
  ">=2500", "500-1000", "1500-2000", "500-1000", ">=2500",
  "1500-2000", ">=2500", "500-1000", ">=2500", ">=2500", ">=2500",
  "1500-2000", ">=2500", ">=2500", "1500-2000", "1500-2000",
  "1500-2000", "500-1000", "500-1000", "500-1000", "1500-2000",
  "1500-2000"
)

# Calculate frequencies for each category
freq_500_1000 <- sum(utilities_expenses == "500-1000")
freq_1500_2000 <- sum(utilities_expenses == "1500-2000")
freq_ge_2500 <- sum(grepl(">=2500", utilities_expenses))  # Using grepl to match the category >=2500

# Create a data frame for the frequencies
utilities_freq_df <- data.frame(
  Category = c("500-1000", "1500-2000", ">=2500"),
  Frequency = c(freq_500_1000, freq_1500_2000, freq_ge_2500)
)

# Plot histogram
barplot(utilities_freq_df$Frequency, names.arg = utilities_freq_df$Category, 
        main = "Utilities Expenses Distribution", xlab = "Utilities Expenses (INR/month)",
        ylab = "Frequency", col = "lightgreen")

# Sample data
transport_expenses <- c(
  "500-1000", ">=1500", ">=1500", "500-1000", "500-1000",
  ">=1500", "500-1000", ">=1500", ">=1500", "500-1000",
  "500-1000", "500-1000", "500-1000", ">=1500", "500-1000",
  "500-1000", ">=1500", "500-1000", ">=1500", ">=1500",
  ">=1500", ">=1500", ">=1500", "500-1000", ">=1500",
  "500-1000", ">=1500", "500-1000", "500-1000", "500-1000",
  ">=1500", ">=1500", ">=1500", "500-1000", ">=1500",
  ">=1500", ">=1500", ">=1500", ">=1500", ">=1500",
  "500-1000", ">=1500", "500-1000", "500-1000", "500-1000",
  ">=1500", "500-1000", ">=1500"
)

# Calculate frequencies for each category
freq_500_1000 <- sum(transport_expenses == "500-1000")
freq_ge_1500 <- sum(grepl(">=1500", transport_expenses))  # Using grepl to match the category >=1500

# Create a data frame for the frequencies
transport_freq_df <- data.frame(
  Category = c("500-1000", ">=1500"),
  Frequency = c(freq_500_1000, freq_ge_1500)
)

# Plot histogram
barplot(transport_freq_df$Frequency, names.arg = transport_freq_df$Category, 
        main = "Transport Expenses Distribution", xlab = "Transport Expenses (INR/month)",
        ylab = "Frequency", col = "lightblue")

# Sample data
meal_expenses <- c(
  ">=3500", "2500-3000", ">=3500", "1000-2000", "2500-3000",
  ">=3500", ">=3500", ">=3500", "2500-3000", "2500-3000",
  "1000-2000", "2500-3000", "1000-2000", ">=3500", ">=3500",
  ">=3500", ">=3500", "2500-3000", "2500-3000", ">=3500",
  ">=3500", ">=3500", ">=3500", "1000-2000", "1000-2000",
  "1000-2000", "2500-3000", "1000-2000", "2500-3000",
  "2500-3000", "1000-2000", "2500-3000", "2500-3000",
  "1000-2000", ">=3500", "2500-3000", "2500-3000",
  ">=3500", ">=3500", ">=3500", ">=3500", "1000-2000",
  ">=3500", "2500-3000", ">=3500", ">=3500", "2500-3000",
  "2500-3000"
)

# Calculate frequencies for each category
freq_1000_2000 <- sum(meal_expenses == "1000-2000")
freq_2500_3000 <- sum(meal_expenses == "2500-3000")
freq_ge_3500 <- sum(meal_expenses == ">=3500")

# Create a data frame for the frequencies
meal_freq_df <- data.frame(
  Category = c("1000-2000", "2500-3000", ">=3500"),
  Frequency = c(freq_1000_2000, freq_2500_3000, freq_ge_3500)
)

# Plot histogram
barplot(meal_freq_df$Frequency, names.arg = meal_freq_df$Category, 
        main = "Meal Expenses Distribution", xlab = "Meal Expenses (INR/month)",
        ylab = "Frequency", col = "violet")




# Affordable and Safe Living Areas
# visualizations (e.g., maps or bar charts) to showcase the safest and most affordable areas for students to live

# Select relevant numeric columns
selected_numeric_data <- dataset[, c("Area_Of_Residence", "Rent_Expenses_INR_month", "Rent_Satisfaction", "Overall_Satisfaction")]

library(ggplot2)

# Plot scatter plot
ggplot(selected_numeric_data, aes(x = Rent_Expenses_INR_month, y = Rent_Satisfaction, color = Area_Of_Residence)) +
  geom_boxplot()+
  geom_jitter() +
  labs(x = "Rent Expenses (INR/month)", y = "Rent_Satisfaction", color = "Area of Residence") +
  ggtitle("Safety and Areas With Least Cost of Rent") +
  theme_minimal()

ggplot(selected_numeric_data, aes(x = Rent_Expenses_INR_month, y = Rent_Satisfaction, color = Area_Of_Residence)) +
  geom_boxplot()+
  geom_jitter() +
  labs(x = "Rent Expenses (INR/month)", y = "Rent_Satisfaction", color = "Area of Residence") +
  ggtitle("Safety and Areas With Least Cost of Rent") +
  theme_minimal()




# Satisfaction Levels and Support Channels
# visualizations (e.g., pie charts) representing satisfaction levels and preferred support channels among students

# Function to calculate mode
row_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# Group by nationality and calculate mode of Overall Satisfaction
nationality_mode <- dataset %>%
  group_by(Nationality) %>%
  summarise(Mode_Satisfaction = as.character(row_mode(Overall_Satisfaction)))

# Calculate mode counts
mode_counts <- table(nationality_mode$Mode_Satisfaction)

# Convert counts to percentages
mode_percentages <- prop.table(mode_counts) * 100

# Create the first dataset
data1 <- data.frame(
  Var1 = c(1, 2, 3, 4, 5),
  Freq = c(9.090909, 9.090909, 45.454545, 18.181818, 18.181818)
)

# Create the second dataset
data2 <- data.frame(
  Mode_Satisfaction = c(3, 3, 5, 1, 3, 4, 2, 5, 3, 3, 4),
  Nationality = c('Cameroon', 'Ghana', 'Ivory Coast', 'Liberia', 'Mali', 'Nigeria', 'Others', 'Sudan', 'Tanzania', 'Togo', 'Zimbabwe')
)

# Merge the two datasets on the common column
merged_df <- merge(data1, data2, by.x = "Var1", by.y = "Mode_Satisfaction")

print(merged_df)

# installing and loading necessary libraries
install.packages("plotly")
library(plotly)

# Create a pie chart using the Freq column for values and Nationality column for labels
pie_chart <- plot_ly(merged_df, labels = ~Nationality, values = ~Freq, type = 'pie')

# Add a title to the pie chart
pie_chart <- pie_chart %>% layout(title = "Distribution of Freq by Nationality")

# Display the pie chart
pie_chart

# Create a donut chart with a hole size of 0.4
donut_chart <- plot_ly(merged_df, labels = ~Nationality, values = ~Freq, type = 'pie', hole = 0.4)

# Add a title to the donut chart
donut_chart <- donut_chart %>% layout(title = "Distribution of Freq by Nationality")

# Display the donut chart
donut_chart


# Install and load the 'plotly' package for interactive plots
install.packages("plotly")
library("plotly")

colnames(dataset) <- c('X', 'Timestamp', 'Full Name', 'Major/Course', 'Gender', 'Nationality', 'Current_Residence', 'Area_Of_Residence', 'Rent_Expenses_INR_month', 'Rent_Satisfaction', 'Utilities Expenses(INR)/month', 'Utilities Satisfaction', 'Transport Expenses(INR)/month', 'Transport Satisfaction', 'Meal Expenses(INR)/month', 'Meal Satisfaction','Overall_Satisfaction', 'FRRO_Related_Issues_Satisfied', 'Financial_Support_Channels', 'Financial Management', 'Healthcare Expenses', 'Emergency Budget Handling', 'Remarks(Helpfulness)')
View(dataset)

# Create a PieDonut chart
plot_ly(dataset, labels = ~`Current_Residence`, type = 'pie', hole = 0.4) %>%
  add_trace(labels = ~`Area_Of_Residence`, type = 'pie', hole = 0.8) %>%
  add_trace(labels = ~`FRRO_Related_Issues_Satisfied`, type = 'pie', hole = 1) %>%
  layout(title = "Correlation between Current Residences, Area of Residence, and FRRO Related Issues")

# PieDonut for current Residence and FRRO related Issues satisfaction
plot_ly(dataset, labels = ~`Current_Residence`, type = 'pie', hole = 0.4) %>%
  add_trace(labels = ~`FRRO_Related_Issues_Satisfied`, type = 'pie', hole = 0.8)

#PieDonut for Area Of residence and FRRO related Issues satisfaction
plot_ly(dataset, labels = ~`Area_Of_Residence`, type = 'pie', hole = 0.3) %>%
  add_trace(labels = ~`FRRO_Related_Issues_Satisfied`, type = 'pie', hole = 0.8)



# Load necessary libraries
require("moonBook")
library("ggplot2")
library("webr")

# Define financial support data
financial_support <- c("family support,other sources", "family support", "other sources", "family support",
                       "other sources", "family support", "family support", "family support", "family support",
                       "family support,other sources", "other sources", "family support,other sources",
                       "family support", "family support", "other sources", "family support,other sources",
                       "family support", "part-time employment", "family support", "family support",
                       "family support", "family support", "family support", "other sources", "family support",
                       "part-time employment", "other sources", "family support", "family support",
                       "family support", "family support", "family support", "family support", "other sources",
                       "family support", "financial aid", "part-time employment", "family support",
                       "family support", "other sources", "family support", "family support", "family support",
                       "family support", "family support", "financial aid,family support,other sources",
                       "family support", "other sources")

# Split the entries and create a new column for each category
financial_support_df <- data.frame(
  family_support = grepl("family support", financial_support),
  part_time_employment = grepl("part-time employment", financial_support),
  financial_aid = grepl("financial aid", financial_support),
  other_sources = grepl("other sources", financial_support)
)

# Calculate frequencies of each category
support_freq <- colSums(financial_support_df)

# Calculate percentages of each category
support_percent <- prop.table(support_freq) * 100

# Create a data frame for the plot
df <- data.frame(financial_support = names(support_percent), share = support_percent)

# Plot pie chart using webr::PieDonut
PieDonut(df, aes(financial_support, count = share), 
         r0 = 0.5, 
         explode = 2,
         start = 3 * pi / 2,
         title = "Financial Support Channels Utilized by Students")



