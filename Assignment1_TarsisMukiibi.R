#NAME: MUKIIBI TARSIS
#ACCESS NO: B30294
#BSDS

install.packages("tzdb")
install.packages("tidyverse")
install.packages("lubridate")
install.packages("readxl")

# Load required libraries
library(tidyverse)
library(lubridate)
library(readxl)

# Load the dataset
setwd("C:/Users/one more child/Desktop/ssignment")
list.files("C:/Users/one more child/Desktop/ssignment")
data <- readxl::read_excel("ida_credits_to_uganda_09-20-2025.csv")
view(data)

# Quick look at the dataset
head(data)    # show first few rows
dim(data)     # number of rows and columns
str(data)     # structure of the data (types of variables)
summary(data) # summary statistics for each column

# Check for missing values
colSums(is.na(data)) # missing values per column
sum(is.na(data))     # total missing values in dataset

# Replace missing values in categorical data using the mode (most common value)
getmode <- function(v) {
  uniqv <- na.omit(unique(v))
  uniqv[which.max(tabulate(match(v, uniqv)))]
}
data$`Credit Status`[is.na(data$`Credit Status`)] <- getmode(data$`Credit Status`)

# Replace missing values in numeric data using the median
data$`Original Principal Amount (US$)`[is.na(data$`Original Principal Amount (US$)`)] <- 
  median(data$`Original Principal Amount (US$)`, na.rm = TRUE)



# QUESTION ONE: Time-series analysis of Disbursed Amount

# Convert the date column to proper Date format
data$`End of Period` <- as.Date(data$`End of Period`)

# Group and sum disbursed amounts by year
disbursement_trend <- data %>%
  mutate(Year = year(`End of Period`)) %>%
  group_by(Year) %>%
  summarise(Total_Disbursement = sum(`Disbursed Amount (US$)`, na.rm = TRUE))

# Plot the yearly trend of disbursements
ggplot(disbursement_trend, aes(x = Year, y = Total_Disbursement)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(color = "red", size = 2) +
  labs(title = "Trend of World Bank Disbursements to Uganda",
       x = "Year",
       y = "Total Disbursed (US$)") +
  theme_minimal()

# EXPLANATION:
# The line chart shows how much money was disbursed each year.  
# Overall, disbursements have grown over time, with some years showing sharp increases 
# (big funding projects) while others are lower (slower activity). 
# This means Uganda has been receiving more World Bank funds over the years.



# QUESTION TWO: Overall Credit Status

# Summarize number of credits and total principal by credit status
credit_status_summary <- data %>%
  group_by(`Credit Status`) %>%
  summarise(
    Count = n(),
    Total_Principal = sum(`Original Principal Amount (US$)`, na.rm = TRUE)
  )

print(credit_status_summary)

# Plot the distribution of credit statuses
ggplot(credit_status_summary, aes(x = `Credit Status`, y = Count, fill = `Credit Status`)) +
  geom_bar(stat = "identity") +
  labs(title = "Distribution of Credit Status for Uganda",
       x = "Credit Status",
       y = "Number of Credits") +
  theme_minimal()

# EXPLANATION:
# Most credits are still active, meaning projects are ongoing.  
# Older loans are mostly marked as Closed or Fully Disbursed, meaning they’re finished.  
# This mix shows Uganda’s active projects today alongside its history of borrowing from the World Bank.



# QUESTION THREE: Original Principal Amount patterns

# Group and sum principal amounts by year
principal_trend <- data %>%
  mutate(Year = year(`End of Period`)) %>%
  group_by(Year) %>%
  summarise(Total_Principal = sum(`Original Principal Amount (US$)`, na.rm = TRUE))

# Plot the yearly trend of principal amounts
ggplot(principal_trend, aes(x = Year, y = Total_Principal)) +
  geom_line(color = "darkgreen", size = 1) +
  geom_point(color = "orange") +
  labs(title = "Trend of Original Principal Amounts Borrowed by Uganda",
       x = "Year",
       y = "Total Principal (US$)") +
  theme_minimal()

# EXPLANATION:
# The chart shows that Uganda’s borrowing amounts have generally increased over time.  
# Recent years show larger loans, meaning bigger projects or higher financial needs.  
# Some spikes appear in certain years, usually linked to major infrastructure or program loans.  

