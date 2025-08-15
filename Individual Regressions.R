
# Load necessary libraries
library(readr)
library(dplyr)
library(tidyr)
library(plm)

# Load the data
data <- read_csv("C:/Users/Celra/OneDrive/Escritorio/HALLE DATA SCIENCE/4. Fourth Semester/Industrial of Economics/Signaling_Data.csv")

# Convert the Date column to Date format
data$Date <- as.Date(data$Date, format="%d/%m/%Y")

# Reshape the data to long format for stock prices and signals
stock_cols <- grep("_USD$|_WON$|_EUR$|_TWD$|_JPY$", names(data), value=TRUE)
signal_cols <- grep("^S_", names(data), value=TRUE)
control_cols <- c("NASDAQ", "SP_500", "Others", "Regulators")

# Initialize a list to store the results
results <- list()

# Loop through each signal
for (signal in signal_cols) {
  # Extract the company name from the signal column
  company_name <- gsub("^S_", "", signal)
  
  # Filter the data for the current signal and stock price
  long_data <- data %>%
    select(Date, all_of(stock_cols), all_of(signal_cols), all_of(control_cols)) %>%
    pivot_longer(cols = all_of(stock_cols), names_to = "Company_Stock", values_to = "Stock_Price") %>%
    pivot_longer(cols = all_of(signal_cols), names_to = "Company_Signal", values_to = "Signal", values_drop_na = TRUE) %>%
    filter(gsub("^S_", "", Company_Signal) == gsub("_.*$", "", Company_Stock) | Company_Signal == signal) %>%
    mutate(Company = gsub("^S_", "", Company_Signal))
  
  # Construct the formula for the regression model
  formula <- as.formula(paste("Stock_Price ~ Signal +", paste(control_cols, collapse = " + ")))
  
  # Perform fixed effects regression
  model <- plm(formula,
               data = long_data, 
               index = c("Company", "Date"), 
               model = "within", 
               effect = "individual")
  

# Print the summary results for each signal
for (company_name in names(results)) {
  cat("Results for signal:", company_name, "\n")
  print(results[[company_name]])
  cat("\n\n")
}

