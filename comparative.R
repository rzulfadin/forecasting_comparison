# -------------------------------------------
# Forecast comparison of Indonesia's GDP data
# -------------------------------------------


# -----------------------------------------------------------------------------
# STEP 1: LIBRARY INITIALIZATION
# -----------------------------------------------------------------------------

library(tidyverse)      # Core data manipulation (dplyr, tidyr, readr)
library(fpp3)           # Forecasting framework (tsibble, fable, feasts)
library(fable.prophet)  # Prophet interface for fable
library(janitor)        # Data cleaning tools
library(lubridate)      # Date manipulation
library(kableExtra)     # Table formatting


# -----------------------------------------------------------------------------
# STEP 2: DATA INGESTION AND INSPECTION
# -----------------------------------------------------------------------------
# Read the CSV file
raw_df <- read_csv("cleaned_pdbs_data.csv", show_col_types = FALSE)

# Clean column names
clean_df <- raw_df %>%
  janitor::clean_names()

# -----------------------------------------------------------------------------
# STEP 3: INDEX CONSTRUCTION (Fixing the "x" labels)
# -----------------------------------------------------------------------------
# The data is already in long format (one row per observation).
# We need to map the 'quarter' column (e.g., "x2010", "x3") to a date.

processed_df <- clean_df %>%
  # Select only relevant columns
  select(sector, quarter, value) %>%
  mutate(
    # Extract the numeric part of the label (e.g., "x2010" -> 2010, "x3" -> 3)
    raw_num = str_extract(quarter, "\\d+") %>% as.numeric(),
    
    # Identify if the label is a Year (e.g., 2010) or a Sequence ID (e.g., 3)
    # Heuristic: Values >= 2000 are years. Values < 100 are sequence columns.
    is_year_label = raw_num >= 2000,
    
    # Calculate the offset in quarters from the start (2010 Q1)
    # Logic: "x2010" was column 2 (index 0). "x3" was column 3 (index 1).
    # If Year Label (e.g., 2011): Offset = (2011 - 2010) * 4 quarters
    # If Seq Label (e.g., 3): Offset = raw_num - 2
    quarter_offset = if_else(
      is_year_label, 
      (raw_num - 2010) * 4, 
      raw_num - 2
    ),
    
    # Construct the proper tsibble time index
    time_index = yearquarter("2010 Q1") + quarter_offset
  ) %>%
  # Drop temp columns and rename value
  select(sector, time_index, gdp_value = value) %>%
  # Ensure no duplicates exist for the same sector/time
  distinct(sector, time_index,.keep_all = TRUE) %>%
  # Remove any missing values
  filter(!is.na(gdp_value)) %>%
  # Convert to tsibble
  as_tsibble(index = time_index, key = sector)

# Validation: Check the range
print(paste("Data range:", min(processed_df$time_index), "to", max(processed_df$time_index)))

# -----------------------------------------------------------------------------
# STEP 4: EXPLORATORY DATA ANALYSIS (EDA)
# -----------------------------------------------------------------------------
# Visualize the Aggregate GDP ("PRODUK DOMESTIK BRUTO")
gdp_aggregate <- processed_df %>%
  filter(sector == "PRODUK DOMESTIK BRUTO")

plot_gdp <- autoplot(gdp_aggregate, gdp_value) +
  labs(
    title = "Indonesia Quarterly GDP (Constant 2010 Prices)",
    subtitle = "2010 Q1 - 2025 Q1: Visualizing Trend and Seasonality",
    y = "Billion Rupiah",
    x = "Quarter"
  ) +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold"))

print(plot_gdp)

# Seasonal Plot (Checking for Eid/Holiday Effects)
# Note: warnings about 'gg_season' deprecation are normal; it still works reliably.
plot_season <- gdp_aggregate %>%
    gg_season(gdp_value, labels = "both") +
    labs(title = "Seasonal Pattern: The 'Sawtooth' Growth Cycle") +
    theme_minimal()
  
print(plot_season)

# -----------------------------------------------------------------------------
# STEP 5: MODEL ESTIMATION
# -----------------------------------------------------------------------------
# Split into Train and Test sets for accuracy assessment
train_data <- processed_df %>%
  filter(time_index <= yearquarter("2022 Q4"))

test_data <- processed_df %>%
  filter(time_index > yearquarter("2022 Q4"))

# Fit models
fit <- train_data %>%
  model(
    # Model 1: Auto ARIMA with Log Transformation
    arima = ARIMA(log(gdp_value)),
    
    # Model 2: Exponential Smoothing (Auto Selection)
    ets = ETS(gdp_value),
    
    # Model 3: Prophet with Multiplicative Seasonality
    # Note: Requires fable.prophet package
    prophet = prophet(gdp_value ~ growth("linear") +
                        season(period = 4, order = 2, type = "multiplicative"))
  )

# Output model details
# This table allows us to see exactly which ARIMA/ETS parameters were chosen
model_report <- fit %>%
  filter(sector == "PRODUK DOMESTIK BRUTO") %>%
  report()

# -----------------------------------------------------------------------------
# STEP 6: FORECASTING AND ACCURACY ASSESSMENT
# -----------------------------------------------------------------------------
# Generate forecasts for the test period
fc_test <- fit %>%
  forecast(new_data = test_data)

# Compute accuracy metrics
accuracy_table <- accuracy(fc_test, processed_df) %>%
  select(sector,.model, RMSE, MAPE, MASE) %>%
  arrange(sector, MAPE)

# Display accuracy for the Aggregate GDP
gdp_accuracy <- accuracy_table %>%
  filter(sector == "PRODUK DOMESTIK BRUTO")

print(gdp_accuracy)

# -----------------------------------------------------------------------------
# STEP 7: FUTURE FORECASTING
# -----------------------------------------------------------------------------
# Refit models on FULL dataset (up to 2025 Q1)
fit_full <- processed_df %>%
  model(
    ets = ETS(gdp_value)
  )

# Forecast 3 years ahead (12 quarters)
fc_future <- fit_full %>%
  forecast(h = "3 years")

# Visualization of future trends
future_plot <- fc_future %>%
  filter(sector == "PRODUK DOMESTIK BRUTO") %>%
  autoplot(processed_df) +
  labs(
    title = "Indonesia GDP Forecast: 2025-2027",
    subtitle = "Projection using ETS(M,A,M) Model",
    y = "GDP (Constant 2010 Prices)",
    x = "Year"
  ) +
  geom_vline(xintercept = as.numeric(yearquarter("2025 Q1")), linetype="dashed", color="red") +
  theme_minimal()

print(future_plot)

