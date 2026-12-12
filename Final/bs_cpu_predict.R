################################################################### 
# Final
# CSCI-E-116
# Brad Spitzbart
# 12/17/2026
################################################################### 
setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Final")

library(forecast)
library(prophet)
library(ggplot2)

# ------------------------------------------------------------
# 1. Read the CSV, skipping metadata before the Day, header
# ------------------------------------------------------------

lines <- readLines("CPU_Hours_Total.csv", warn = FALSE)
header_line <- which(grepl("^Day,", trimws(lines)))[1]

if (is.na(header_line)) {
  stop("Couldn't find the data header beginning with 'Day,'.")
}

dat <- read.csv(
  text = paste(lines[header_line:length(lines)], collapse = "\n"),
  check.names = FALSE
)

# The table should have a Day column and one CPU-hours column.
if (ncol(dat) < 2) {
  stop("Expected a date column and a CPU-hours column.")
}

dat <- dat[, 1:2]
names(dat) <- c("date", "cpu_hours")

dat$date <- as.Date(dat$date)
dat$cpu_hours <- as.numeric(dat$cpu_hours)

# Keep rows with dates. Keep missing CPU values as NA so they can be
# identified as missing observations in the daily training calendar.
dat <- dat[!is.na(dat$date), ]
dat <- dat[order(dat$date), ]

if (anyDuplicated(dat$date)) {
  stop("Duplicate dates found. Resolve them before fitting.")
}

# Rows with observed CPU-hour values are used by OLS and Prophet.
observed <- dat[!is.na(dat$cpu_hours), ]

if (nrow(observed) == 0) {
  stop("No valid CPU-hour observations found.")
}

last_observed_date <- max(observed$date)

# Forecast the next 365 days after the final observed date.
future_dates <- seq(
  from = last_observed_date + 1,
  by = "day",
  length.out = 365
)
h <- length(future_dates)

cat("Last observed date:", as.character(last_observed_date), "\n")
cat("Forecast period:",
    as.character(min(future_dates)), "to",
    as.character(max(future_dates)), "\n")

# ------------------------------------------------------------
# 2. Create a complete daily series for ARIMA, ETS, seasonal-naive
# ------------------------------------------------------------

all_history_dates <- seq(
  from = min(observed$date),
  to = last_observed_date,
  by = "day"
)

history_calendar <- data.frame(date = all_history_dates)
history_calendar$cpu_hours <- observed$cpu_hours[
  match(history_calendar$date, observed$date)
]

cat("Missing historical daily values to interpolate:",
    sum(is.na(history_calendar$cpu_hours)), "\n")

# Interpolate only for models that need a regular daily time series.
y_history <- ts(history_calendar$cpu_hours, frequency = 7)
y_history <- forecast::na.interp(y_history)

# ------------------------------------------------------------
# 3. OLS model 1: linear trend only
#     cpu_hours ~ trend
# ------------------------------------------------------------

trend_origin <- min(observed$date)

ols_data <- observed
ols_data$trend <- as.numeric(ols_data$date - trend_origin)

ols_trend_fit <- lm(cpu_hours ~ trend, data = ols_data)

future_ols <- data.frame(
  trend = as.numeric(future_dates - trend_origin)
)

pred_ols_trend <- as.numeric(
  predict(ols_trend_fit, newdata = future_ols)
)

# ------------------------------------------------------------
# 4. OLS model 2: linear trend plus weekday effects
# ------------------------------------------------------------

weekday_levels <- as.character(0:6)  # Sunday=0 through Saturday=6

ols_data$weekday <- factor(
  as.POSIXlt(ols_data$date)$wday,
  levels = weekday_levels
)

ols_weekday_fit <- lm(
  cpu_hours ~ trend + weekday,
  data = ols_data
)

future_ols_weekday <- data.frame(
  trend = as.numeric(future_dates - trend_origin),
  weekday = factor(
    as.POSIXlt(future_dates)$wday,
    levels = weekday_levels
  )
)

pred_ols_weekday <- as.numeric(
  predict(ols_weekday_fit, newdata = future_ols_weekday)
)

# ------------------------------------------------------------
# 5. Seasonal ARIMA
# ------------------------------------------------------------

arima_fit <- forecast::auto.arima(
  y_history,
  seasonal = TRUE
)

pred_arima <- as.numeric(
  forecast::forecast(arima_fit, h = h)$mean
)

# ------------------------------------------------------------
# 6. ETS
# ------------------------------------------------------------

ets_fit <- forecast::ets(y_history)

pred_ets <- as.numeric(
  forecast::forecast(ets_fit, h = h)$mean
)

# ------------------------------------------------------------
# 7. Prophet with weekly and yearly seasonality
# ------------------------------------------------------------

prophet_data <- data.frame(
  ds = observed$date,
  y = observed$cpu_hours
)

prophet_fit <- prophet::prophet(
  prophet_data,
  weekly.seasonality = TRUE,
  yearly.seasonality = TRUE,
  daily.seasonality = FALSE
)

prophet_output <- predict(
  prophet_fit,
  data.frame(ds = future_dates)
)

pred_prophet <- as.numeric(prophet_output$yhat)

# ------------------------------------------------------------
# 8. Weekly seasonal-naive baseline
# ------------------------------------------------------------

pred_snaive <- as.numeric(
  forecast::snaive(y_history, h = h)$mean
)

# ------------------------------------------------------------
# 9. Combine all forecasts into one table
# ------------------------------------------------------------

predictions <- data.frame(
  date = future_dates,
  OLS_Trend = pred_ols_trend,
  OLS_Weekday = pred_ols_weekday,
  ARIMA = pred_arima,
  ETS = pred_ets,
  Prophet = pred_prophet,
  SeasonalNaive = pred_snaive,
  check.names = FALSE
)

print(head(predictions))
print(tail(predictions))

# ------------------------------------------------------------
# 10. Summarize forecast totals and daily averages
# ------------------------------------------------------------

model_names <- c(
  "OLS_Trend",
  "OLS_Weekday",
  "ARIMA",
  "ETS",
  "Prophet",
  "SeasonalNaive"
)

forecast_long <- do.call(rbind, lapply(model_names, function(model_name) {
  data.frame(
    date = predictions$date,
    model = model_name,
    cpu_hours = predictions[[model_name]]
  )
}))

forecast_summary <- do.call(rbind, lapply(model_names, function(model_name) {
  values <- predictions[[model_name]]
  
  data.frame(
    Model = model_name,
    Forecast_Days = length(values),
    Total_CPU_Hours = sum(values, na.rm = TRUE),
    Mean_Daily_CPU_Hours = mean(values, na.rm = TRUE)
  )
}))

print(forecast_summary, row.names = FALSE)

# ------------------------------------------------------------
# 11. Plot recent history and all forecasts
# ------------------------------------------------------------

# Show the last three years of observed data, when available.
plot_start <- max(
  min(observed$date),
  last_observed_date - round(3 * 365.25)
)

history_plot <- observed[
  observed$date >= plot_start,
  c("date", "cpu_hours")
]
names(history_plot) <- c("date", "value")
history_plot$series <- "Actual"

forecast_plot <- data.frame(
  date = rep(predictions$date, times = length(model_names)),
  value = unlist(predictions[model_names], use.names = FALSE),
  series = rep(model_names, each = nrow(predictions))
)

plot_data <- rbind(history_plot, forecast_plot)
plot_data$series <- factor(
  plot_data$series,
  levels = c("Actual", model_names)
)

p <- ggplot(plot_data, aes(x = date, y = value, color = series)) +
  geom_line(linewidth = 0.7) +
  geom_vline(
    xintercept = as.numeric(last_observed_date),
    linetype = "dashed",
    color = "gray40"
  ) +
  labs(
    title = "CPU hours: recent history and next 365 days",
    subtitle = paste(
      "Forecast starts",
      as.character(min(future_dates)),
      "| Dashed line marks last observed date"
    ),
    x = "Date",
    y = "CPU hours",
    color = "Series"
  ) +
  theme_minimal()

print(p)

# ------------------------------------------------------------
# 12. Save outputs
# ------------------------------------------------------------

write.csv(
  predictions,
  "cpu_hours_next_365_days_predictions.csv",
  row.names = FALSE
)

write.csv(
  forecast_summary,
  "cpu_hours_next_365_days_summary.csv",
  row.names = FALSE
)

ggsave(
  "cpu_hours_next_365_days_plot.png",
  p,
  width = 12,
  height = 7
)

