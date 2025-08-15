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

# Define the event window (e.g., 0 to 3 days around the event)
event_window <- 0:3

# Function to calculate abnormal returns
calculate_abnormal_returns <- function(stock_prices, market_index) {
  market_model <- lm(stock_prices ~ market_index)
  predicted_returns <- predict(market_model)
  abnormal_returns <- stock_prices - predicted_returns
  return(abnormal_returns)
}

# Function to process each signal and calculate abnormal returns
process_signal <- function(signal, event_day) {
  company_name <- gsub("^S_", "", signal)
  
  # Find the appropriate stock column
  stock_col <- grep(paste0("^", company_name, "_(USD|EUR|WON|TWD|JPY)$"), names(data), value = TRUE)
  
  if (length(stock_col) == 0) {
    cat("No stock column found for signal:", signal, "\n")
    return(NULL)
  }
  
  window_range <- seq.Date(from = event_day + min(event_window), to = event_day + max(event_window), by = "days")
  
  # Filter data for the event window
  window_data <- data %>% filter(Date %in% window_range)
  
  if (nrow(window_data) < length(event_window)) {
    cat("Insufficient data for event window for signal:", signal, "on event day:", event_day, "\n")
    return(NULL)
  }
  
  # Get stock prices and market index for the event window
  stock_prices <- window_data[[stock_col]]
  market_index <- window_data$NASDAQ
  
  # Calculate abnormal returns for the event window
  abnormal_returns <- calculate_abnormal_returns(stock_prices, market_index)
  
  # Create a data frame for this event window
  window_data <- window_data %>%
    mutate(Abnormal_Returns = abnormal_returns,
           Event_Day = as.character(event_day),
           Company = company_name)
  
  return(window_data)
}

# Combine signals into a single long format data frame
signal_long_data <- data %>%
  pivot_longer(cols = all_of(signal_cols), names_to = "Signal", values_to = "Signal_Value") %>%
  filter(Signal_Value == 1)

# Check for overlapping signals
signal_long_data <- signal_long_data %>%
  arrange(Date, Signal)

# Initialize an empty data frame to store the results
results <- data.frame()

# Process each event day for each signal
for (i in 1:nrow(signal_long_data)) {
  signal <- signal_long_data$Signal[i]
  event_day <- signal_long_data$Date[i]
  
  cat("Processing signal:", signal, "on event day:", event_day, "\n")
  
  window_data <- process_signal(signal, event_day)
  
  if (!is.null(window_data)) {
    results <- bind_rows(results, window_data)
  }
}

# Ensure Event_Day and Company are in the data
if (!"Event_Day" %in% colnames(results)) {
  cat("Event_Day column not found in results\n")
}

if (!"Company" %in% colnames(results)) {
  cat("Company column not found in results\n")
}

# Calculate cumulative abnormal returns (CAR)
car_data <- results %>%
  group_by(Event_Day, Company) %>%
  summarize(CAR = sum(Abnormal_Returns, na.rm = TRUE), .groups = 'drop')

# Display the results
print(car_data)

# Print the summary results for each signal
for (company_name in unique(car_data$Company)) {
  cat("Results for signal:", company_name, "\n")
  print(car_data %>% filter(Company == company_name))
  cat("\n\n")
}
