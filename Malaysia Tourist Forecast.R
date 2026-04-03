
# 1. LOAD LIBRARIES

library(readr)
library(dplyr)
library(prophet)
library(ggplot2)
library(scales)
library(lubridate)

options(scipen = 999)


# 2. LOAD DATA

data <- read_csv("E:/Assignment/2nd 2nd/cs/arrivals.csv")

# Check column names
print(colnames(data))


# 3. DATA CLEANING & PREPARATION


# (A) Standardize column names
data <- data %>%
  rename(
    date = date,
    country = country,
    arrivals = arrivals,
    male = arrivals_male,
    female = arrivals_female
  )

# (B) Convert date format
data$date <- as.Date(data$date, format = "%d/%m/%Y")

# Remove invalid dates
data <- data %>% filter(!is.na(date))

# (C) Handle missing values
data <- data %>%
  mutate(
    arrivals = ifelse(is.na(arrivals), 0, arrivals),
    male = ifelse(is.na(male), 0, male),
    female = ifelse(is.na(female), 0, female)
  )

# (D) Remove duplicates
data <- data %>% distinct()

# (E) Validate consistency (arrivals = male + female)
data <- data %>%
  mutate(arrivals = male + female)

# (F) Remove invalid values
data <- data %>% filter(arrivals >= 0)

# (G) Sort data
data <- data %>% arrange(date)


# 4. TOTAL MALAYSIA FORECAST (ALL DATA)

df_total <- data %>%
  group_by(date) %>%
  summarise(y = sum(arrivals, na.rm = TRUE)) %>%
  rename(ds = date) %>%
  arrange(ds)

# Fit Prophet model
m_total <- prophet(df_total, yearly.seasonality = TRUE)

# Forecast next 60 months
future_total <- make_future_dataframe(m_total, periods = 60, freq = "month")
forecast_total <- predict(m_total, future_total)

# Plot TOTAL forecast
plot(m_total, forecast_total) +
  ggtitle("Total Tourist Arrivals Forecast (Malaysia: 2025–2030)") +
  xlab("Year") +
  ylab("Number of Tourists") +
  scale_y_continuous(labels = label_comma()) +
  theme_minimal()


# 5. COUNTRY-LEVEL FORECAST

target_countries <- c("ALL", "SGP", "IDN", "THA", "CHN", "BRN")

all_plots <- list()

for (cntry in target_countries) {
  
  message("Processing: ", cntry)
  
  df_p <- data %>%
    filter(country == cntry & date >= as.Date("2022-01-01")) %>%
    select(ds = date, y = arrivals) %>%
    group_by(ds) %>%
    summarise(y = sum(y, na.rm = TRUE)) %>%
    arrange(ds)
  
  # Skip if insufficient data
  if (nrow(df_p) < 10) {
    message("Skipping ", cntry, " (not enough data)")
    next
  }
  
  # Fit model
  m <- prophet(df_p, yearly.seasonality = TRUE)
  
  # Forecast
  future <- make_future_dataframe(m, periods = 60, freq = "month")
  forecast <- predict(m, future)
  
  # Plot
  p <- plot(m, forecast) +
    ggtitle(paste("Tourist Arrival Forecast (2025–2030):", cntry)) +
    xlab("Year") +
    ylab("Number of Tourists") +
    scale_y_continuous(labels = label_comma()) +
    theme_minimal()
  
  all_plots[[cntry]] <- p
}


# 6. DISPLAY PLOTS

print(all_plots[["ALL"]])
print(all_plots[["SGP"]])
print(all_plots[["IDN"]])
print(all_plots[["THA"]])
print(all_plots[["CHN"]])
print(all_plots[["BRN"]])


# 7. TREND & SEASONALITY

p <- prophet_plot_components(m_total, forecast_total)


p$trend <- p$trend + 
  scale_y_continuous(labels = label_comma()) +
  ylab("Total Tourist Arrivals Trend")

p$yearly <- p$yearly + 
  scale_y_continuous(labels = label_comma()) +
  ylab("Seasonal Pattern")

print(p)