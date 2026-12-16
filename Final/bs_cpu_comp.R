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

# First table column is Day; second is CPU hours
names(dat) <- c("date", "cpu_hours")

dat$date <- as.Date(dat$date)
dat$cpu_hours <- as.numeric(dat$cpu_hours)
dat <- dat[complete.cases(dat), ]
dat <- dat[order(dat$date), ]

if (anyDuplicated(dat$date)) {
  stop("Duplicate dates found. Resolve these before fitting.")
}
ggplot(dat, aes(x = date, y = cpu_hours / 1000)) +
  geom_point(alpha = 0.4) +
  labs(x = "Time", y = "cpu_hours/1000") +
  theme_minimal() +
  theme(aspect.ratio = 0.25)

# ------------------------------------------------------------
# 2. Define training and testing periods
# ------------------------------------------------------------

cutoff_date <- as.Date("2026-06-01")
test_start  <- as.Date("2026-06-01")
test_end    <- as.Date("2026-11-30")

train <- dat[dat$date < cutoff_date, ]
test  <- dat[dat$date >= test_start & dat$date <= test_end, ]

if (nrow(train) == 0) {
  stop("No training data before June 1, 2026.")
}
if (nrow(test) == 0) {
  stop("No observed test data from June through November 2026.")
}

# ------------------------------------------------------------
# 3. Create a complete daily training series for time-series models
# ------------------------------------------------------------

# Any dates absent from the original training rows become NA.
train_dates <- seq(min(train$date), as.Date("2026-05-31"), by = "day")

train_calendar <- data.frame(date = train_dates)
train_calendar$cpu_hours <- train$cpu_hours[
  match(train_calendar$date, train$date)
]

cat("Missing training dates to interpolate:",
    sum(is.na(train_calendar$cpu_hours)), "\n")

# Interpolate missing training observations for ARIMA, ETS,
# and seasonal-naive. Do not replace missing dates with zero
# unless zero is the actual CPU-hours value.
y_train <- ts(train_calendar$cpu_hours, frequency = 7)
y_train <- forecast::na.interp(y_train)

# Forecast every calendar day in the test window.
test_dates <- seq(test_start, test_end, by = "day")
h <- length(test_dates)

cat("Missing test dates (not scored):",
    sum(!test_dates %in% test$date), "\n")

# ------------------------------------------------------------
# 4. OLS model 1: linear trend only
#     cpu_hours ~ trend
# ------------------------------------------------------------

trend_origin <- min(train$date)

train_ols <- train
train_ols$trend <- as.numeric(train_ols$date - trend_origin)

ols_trend_fit <- lm(cpu_hours ~ trend, data = train_ols)

test_ols <- test
test_ols$trend <- as.numeric(test_ols$date - trend_origin)

pred_ols_trend <- as.numeric(
  predict(ols_trend_fit, newdata = test_ols)
)

# ------------------------------------------------------------
# 5. OLS model 2: linear trend plus weekday effects
# ------------------------------------------------------------

weekday_levels <- as.character(0:6)  # Sunday=0 through Saturday=6

train_ols$weekday <- factor(
  as.POSIXlt(train_ols$date)$wday,
  levels = weekday_levels
)

test_ols$weekday <- factor(
  as.POSIXlt(test_ols$date)$wday,
  levels = weekday_levels
)

ols_weekday_fit <- lm(
  cpu_hours ~ trend + weekday,
  data = train_ols
)

pred_ols_weekday <- as.numeric(
  predict(ols_weekday_fit, newdata = test_ols)
)

# ------------------------------------------------------------
# 6. Seasonal ARIMA
# ------------------------------------------------------------

arima_fit <- forecast::auto.arima(
  y_train,
  seasonal = TRUE
)

pred_arima_all <- as.numeric(
  forecast::forecast(arima_fit, h = h)$mean
)

# ------------------------------------------------------------
# 7. ETS
# ------------------------------------------------------------

ets_fit <- forecast::ets(y_train)

pred_ets_all <- as.numeric(
  forecast::forecast(ets_fit, h = h)$mean
)

# ------------------------------------------------------------
# 8. Prophet with weekly and yearly seasonality
# ------------------------------------------------------------

# Prophet expects a date column named ds and a value column named y.
prophet_train <- data.frame(
  ds = train$date,
  y = train$cpu_hours
)

prophet_fit <- prophet::prophet(
  prophet_train,
  weekly.seasonality = TRUE,
  yearly.seasonality = TRUE,
  daily.seasonality = FALSE
)

prophet_test_dates <- data.frame(ds = test$date)
prophet_output <- predict(prophet_fit, prophet_test_dates)
pred_prophet <- as.numeric(prophet_output$yhat)

# ------------------------------------------------------------
# 9. Weekly seasonal-naive baseline
# ------------------------------------------------------------

pred_snaive_all <- as.numeric(
  forecast::snaive(y_train, h = h)$mean
)

# ------------------------------------------------------------
# 10. Align full-calendar forecasts to observed test dates
# ------------------------------------------------------------

test_idx <- match(test$date, test_dates)

pred_df <- data.frame(
  date = test$date,
  actual = test$cpu_hours,
  OLS_Trend = pred_ols_trend,
  OLS_Weekday = pred_ols_weekday,
  ARIMA = pred_arima_all[test_idx],
  ETS = pred_ets_all[test_idx],
  Prophet = pred_prophet,
  SeasonalNaive = pred_snaive_all[test_idx],
  check.names = FALSE
)

# ------------------------------------------------------------
# 11. Accuracy table
# ------------------------------------------------------------

model_names <- c(
  "OLS_Trend",
  "OLS_Weekday",
  "ARIMA",
  "ETS",
  "Prophet",
  "SeasonalNaive"
)

# Adjusted R-squared is an in-sample statistic for the two OLS fits.
# It is not calculated for the forecasting methods.
adjusted_r2 <- c(
  OLS_Trend = summary(ols_trend_fit)$adj.r.squared,
  OLS_Weekday = summary(ols_weekday_fit)$adj.r.squared,
  ARIMA = NA_real_,
  ETS = NA_real_,
  Prophet = NA_real_,
  SeasonalNaive = NA_real_
)

scores <- do.call(rbind, lapply(model_names, function(model_name) {
  actual <- pred_df$actual
  predicted <- pred_df[[model_name]]
  error <- predicted - actual
  
  # MAPE is calculated only where actual values are nonzero.
  nonzero <- actual != 0
  
  data.frame(
    Model = model_name,
    Test_RMSE = sqrt(mean(error^2, na.rm = TRUE)),
    Test_MAE = mean(abs(error), na.rm = TRUE),
    Test_MAPE_percent = if (any(nonzero)) {
      100 * mean(abs(error[nonzero] / actual[nonzero]), na.rm = TRUE)
    } else {
      NA_real_
    },
    Train_Adjusted_R2 = unname(adjusted_r2[model_name])
  )
}))

scores <- scores[order(scores$Test_RMSE), ]
print(scores, row.names = FALSE)

# 12_0 Summaries
summary(ols_trend_fit)
summary(ols_weekday_fit)
summary(arima_fit)
summary(ets_fit)
summary(prophet_fit)
# ------------------------------------------------------------
# 12. Prepare data for plots
# ------------------------------------------------------------

comparison <- do.call(rbind, lapply(model_names, function(model_name) {
  data.frame(
    date = pred_df$date,
    actual = pred_df$actual,
    model = model_name,
    predicted = pred_df[[model_name]]
  )
}))

comparison$model <- factor(comparison$model, levels = model_names)

# ------------------------------------------------------------
# 13. Plot all forecasts together
# ------------------------------------------------------------

p_overlay <- ggplot() +
  geom_line(
    data = test,
    aes(x = date, y = cpu_hours, color = "Actual"),
    linewidth = 0.7
  ) +
  geom_line(
    data = comparison,
    aes(x = date, y = predicted, color = model),
    linewidth = 0.7
  ) +
  scale_color_manual(
    values = c(
      "Actual" = "black",
      "OLS_Trend" = "#D55E00",
      "OLS_Weekday" = "#E69F00",
      "ARIMA" = "#0072B2",
      "ETS" = "#009E73",
      "Prophet" = "#CC79A7",
      "SeasonalNaive" = "#56B4E9"
    )
  ) +
  labs(
    title = "June–November 2026: actual CPU hours vs. forecasts",
    x = "Date",
    y = "CPU hours",
    color = "Series"
  ) +
  theme_minimal()

print(p_overlay)

# ------------------------------------------------------------
# 14. Plot each method in its own panel
# ------------------------------------------------------------

p_facets <- ggplot(comparison, aes(x = date)) +
  geom_line(
    aes(y = actual),
    color = "black",
    linewidth = 0.7
  ) +
  geom_line(
    aes(y = predicted),
    color = "steelblue",
    linewidth = 0.7
  ) +
  facet_wrap(~model, ncol = 1, scales = "free_y") +
  labs(
    title = "Forecast comparison by method",
    subtitle = "Black = observed CPU hours; blue = forecast",
    x = "Date",
    y = "CPU hours"
  ) +
  theme_minimal()

print(p_facets)

# ------------------------------------------------------------
# 15. Optional: save results
# ------------------------------------------------------------

ggsave("forecast_overlay.png", p_overlay, width = 10, height = 6)
ggsave("forecast_facets.png", p_facets, width = 10, height = 12)

write.csv(scores, "forecast_scores.csv", row.names = FALSE)
write.csv(pred_df, "forecast_predictions.csv", row.names = FALSE)

# ------------------------------------------------------------
# 16. Refit all models on the full history and forecast 365 days
# ------------------------------------------------------------

# Check that the cleaned data is ready
if (anyDuplicated(dat$date)) {
  stop("dat still contains duplicate dates; resolve them before forecasting.")
}

full_data <- dat[
  !is.na(dat$date) & !is.na(dat$cpu_hours),
  c("date", "cpu_hours")
]
full_data <- full_data[order(full_data$date), ]

if (nrow(full_data) == 0) {
  stop("No valid date/CPU-hour observations in dat.")
}

last_date <- max(full_data$date)
future_dates <- seq(last_date + 1, by = "day", length.out = 365)
h <- length(future_dates)

cat("Last observed date:", as.character(last_date), "\n")
cat("Forecast period:", as.character(min(future_dates)), "to",
    as.character(max(future_dates)), "\n")

# ------------------------------------------------------------
# Create complete daily history for ARIMA, ETS, seasonal-naive
# ------------------------------------------------------------

history_dates <- seq(min(full_data$date), last_date, by = "day")
history_calendar <- data.frame(date = history_dates)

history_calendar$cpu_hours <- full_data$cpu_hours[
  match(history_calendar$date, full_data$date)
]

cat("Missing historical daily values to interpolate:",
    sum(is.na(history_calendar$cpu_hours)), "\n")

y_full <- ts(history_calendar$cpu_hours, frequency = 7)
y_full <- forecast::na.interp(y_full)

# ------------------------------------------------------------
# OLS 1: linear trend only
# ------------------------------------------------------------

trend_origin <- min(full_data$date)

ols_full <- full_data
ols_full$trend <- as.numeric(ols_full$date - trend_origin)

ols_trend_full_fit <- lm(cpu_hours ~ trend, data = ols_full)

future_ols <- data.frame(
  trend = as.numeric(future_dates - trend_origin)
)

pred_ols_trend <- as.numeric(
  predict(ols_trend_full_fit, newdata = future_ols)
)

# ------------------------------------------------------------
# OLS 2: linear trend plus weekday effects
# ------------------------------------------------------------

weekday_levels <- as.character(0:6)  # Sunday=0 through Saturday=6

ols_full$weekday <- factor(
  as.POSIXlt(ols_full$date)$wday,
  levels = weekday_levels
)

ols_weekday_full_fit <- lm(
  cpu_hours ~ trend + weekday,
  data = ols_full
)

future_ols_weekday <- data.frame(
  trend = as.numeric(future_dates - trend_origin),
  weekday = factor(
    as.POSIXlt(future_dates)$wday,
    levels = weekday_levels
  )
)

pred_ols_weekday <- as.numeric(
  predict(ols_weekday_full_fit, newdata = future_ols_weekday)
)

# ------------------------------------------------------------
# Seasonal ARIMA
# ------------------------------------------------------------

arima_full_fit <- forecast::auto.arima(
  y_full,
  seasonal = TRUE
)

pred_arima <- as.numeric(
  forecast::forecast(arima_full_fit, h = h)$mean
)

# ------------------------------------------------------------
# ETS
# ------------------------------------------------------------

ets_full_fit <- forecast::ets(y_full)

pred_ets <- as.numeric(
  forecast::forecast(ets_full_fit, h = h)$mean
)

# ------------------------------------------------------------
# Prophet: weekly and yearly seasonality
# ------------------------------------------------------------

prophet_full_data <- data.frame(
  ds = full_data$date,
  y = full_data$cpu_hours
)

prophet_full_fit <- prophet::prophet(
  prophet_full_data,
  weekly.seasonality = TRUE,
  yearly.seasonality = TRUE,
  daily.seasonality = FALSE
)

prophet_future <- data.frame(ds = future_dates)
prophet_full_output <- predict(prophet_full_fit, prophet_future)

pred_prophet <- as.numeric(prophet_full_output$yhat)
prophet_plot_components(m, forecast)
# ------------------------------------------------------------
# Weekly seasonal-naive baseline
# ------------------------------------------------------------

pred_snaive <- as.numeric(
  forecast::snaive(y_full, h = h)$mean
)

# ------------------------------------------------------------
# Combine forecasts
# ------------------------------------------------------------

predictions_1yr <- data.frame(
  date = future_dates,
  OLS_Trend = pred_ols_trend,
  OLS_Weekday = pred_ols_weekday,
  ARIMA = pred_arima,
  ETS = pred_ets,
  Prophet = pred_prophet,
  SeasonalNaive = pred_snaive,
  check.names = FALSE
)

# Forecast totals and average daily CPU hours
forecast_models <- c(
  "OLS_Trend",
  "OLS_Weekday",
  "ARIMA",
  "ETS",
  "Prophet"
#  "SeasonalNaive"
)

forecast_summary_1yr <- do.call(rbind, lapply(
  forecast_models,
  function(model_name) {
    values <- predictions_1yr[[model_name]]
    
    data.frame(
      Model = model_name,
      Forecast_Days = length(values),
      Total_CPU_Hours = sum(values, na.rm = TRUE),
      Mean_Daily_CPU_Hours = mean(values, na.rm = TRUE)
    )
  }
))

print(forecast_summary_1yr, row.names = FALSE)

# ------------------------------------------------------------
# Plot last 3 years of observations and the 365-day forecasts
# ------------------------------------------------------------

plot_start <- max(
  min(full_data$date),
  last_date - round(3 * 365.25)
)

history_plot <- full_data[full_data$date >= plot_start, ]
names(history_plot) <- c("date", "value")
history_plot$series <- "Actual"

forecast_plot <- do.call(rbind, lapply(
  forecast_models,
  function(model_name) {
    data.frame(
      date = predictions_1yr$date,
      value = predictions_1yr[[model_name]],
      series = model_name
    )
  }
))

plot_data_1yr <- rbind(history_plot, forecast_plot)

p_forecast_1yr <- ggplot(
  plot_data_1yr,
  aes(x = date, y = value, color = series)
) +
  geom_line(linewidth = 0.7) +
  geom_vline(
    xintercept = as.numeric(last_date),
    linetype = "dashed",
    color = "gray40"
  ) +
  labs(
    title = "CPU hours: recent history and next 365 days",
    subtitle = "Dashed line marks the last observed date",
    x = "Date",
    y = "CPU hours",
    color = "Series"
  ) +
  theme_minimal()

print(p_forecast_1yr)

# ------------------------------------------------------------
# Save forecasts, summary table, and plot
# ------------------------------------------------------------

write.csv(
  predictions_1yr,
  "cpu_hours_next_365_days_predictions.csv",
  row.names = FALSE
)

write.csv(
  forecast_summary_1yr,
  "cpu_hours_next_365_days_summary.csv",
  row.names = FALSE
)

ggsave(
  "cpu_hours_next_365_days_plot.png",
  p_forecast_1yr,
  width = 12,
  height = 7
)

# ------------------------------------------------------------
# Plot observed data from 2026 onward and the 365-day forecasts
# ------------------------------------------------------------

plot_start <- as.Date("2026-01-01")

history_plot <- full_data[full_data$date >= plot_start, ]
names(history_plot) <- c("date", "value")
history_plot$series <- "Actual"

forecast_plot <- do.call(rbind, lapply(
  forecast_models,
  function(model_name) {
    data.frame(
      date = predictions_1yr$date,
      value = predictions_1yr[[model_name]],
      series = model_name
    )
  }
))
plot_data_1yr <- rbind(history_plot, forecast_plot)

p_forecast_1yr <- ggplot(
  plot_data_1yr,
  aes(x = date, y = value, color = series)
) +
  geom_line(linewidth = 0.7) +
  geom_vline(
    xintercept = as.numeric(last_date),
    linetype = "dashed",
    color = "gray40"
  ) +
  scale_x_date(
    limits = c(plot_start, max(predictions_1yr$date)),
    date_breaks = "2 months",
    date_labels = "%b %Y"
  ) +
  labs(
    title = "CPU hours from 2026 onward",
    subtitle = "Dashed line marks the last observed date",
    x = "Date",
    y = "CPU hours",
    color = "Series"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p_forecast_1yr)

