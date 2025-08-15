
# Load necessary libraries
library(readr)
library(dplyr)
library(tidyr)
library(broom)

# Load the data
data <- read_csv("C:/Users/Celra/OneDrive/Escritorio/HALLE DATA SCIENCE/4. Fourth Semester/Industrial of Economics/Signaling_Data.csv")

# Convert the Date column to Date format
data$Date <- as.Date(data$Date, format="%d/%m/%Y")

# Reshape the data to long format for stock prices and signals
stock_cols <- grep("_USD$|_WON$|_EUR$|_TWD$|_JPY$", names(data), value=TRUE)
signal_cols <- grep("^S_", names(data), value=TRUE)

# Function to prepare data for OLS regression
prepare_data_for_regression <- function(data, stock_col, signal_cols) {
  data %>%
    select(all_of(stock_col), all_of(signal_cols)) %>%
    pivot_longer(cols = all_of(signal_cols), names_to = "Signal", values_to = "Signal_Value") %>%
    filter(Signal_Value == 1) %>%
    mutate(Signal = gsub("^S_", "", Signal)) %>%
    mutate(Signal_Value = as.numeric(Signal_Value)) %>%
    pivot_wider(names_from = Signal, values_from = Signal_Value, values_fill = list(Signal_Value = 0))
}

# Function to perform OLS regression
perform_ols_regression <- function(data, stock_col) {
  formula <- as.formula(paste(stock_col, "~ ."))
  model <- lm(formula, data = data)
  return(tidy(model))
}

# Initialize a list to store regression results
regression_results <- list()

# Perform OLS regression for each stock column
for (stock_col in stock_cols) {
  # Prepare data for regression
  reg_data <- tryCatch({
    prepare_data_for_regression(data, stock_col, signal_cols)
  }, error = function(e) {
    message("Error in preparing data for stock column: ", stock_col)
    message(e)
    return(NULL)
  })
  
  # Skip if data preparation failed
  if (is.null(reg_data)) next
  
  # Perform OLS regression
  result <- tryCatch({
    perform_ols_regression(reg_data, stock_col)
  }, error = function(e) {
    message("Error in performing regression for stock column: ", stock_col)
    message(e)
    return(NULL)
  })
  
  # Skip if regression failed
  if (is.null(result)) next
  
  # Store the results
  regression_results[[stock_col]] <- result
}

# Print regression results for each firm
for (stock_col in names(regression_results)) {
  cat("Regression results for stock:", stock_col, "\n")
  print(regression_results[[stock_col]])
  cat("\n\n")
}

