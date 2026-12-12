######################################################################################################
# H08 - Part A
# State Space Model and Structural Change
# Brad Spitzbart
# CSCI-E-116 11/11/2026
# Created from H08b_structTS.R and GPT-6 Luna 
# By William Yu, UCLA Anderson Forecast
# 4/1/2026
# Reference: State Space Models in R, Journal of Statistical Software, May 2011, 41(4)
# https://www.rdocumentation.org/packages/stats/versions/3.6.2/topics/StructTS
###################################################################################################### 
library(readxl)  
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(mice)
library(tseries) 
library(vars)
library(lmtest)
library(forecast)
library(xts)
library(fredr) 

setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Week8/Data_and_Script_7/")
macro = read_xlsx("W09c_macro.xlsx") 
str(macro)
summary(macro)
macro1 = macro[,-1] # Delete the first column time stamp

# Principal Component Analysis
macro2 = prcomp(macro1, scale=TRUE)
# Scale=T means standardize or normalize the different scales of variables
summary(macro2)
# PC1: 53%, PC2:21%, PC3: 6.4%, PC4: 5.9%, PC5: 3.4%. Accumulated: 90%
macro2$center
macro2$scale
macro2$rotation  #loading factor
pc3 = macro2$x[,1:3] # The first 3 PCs
# Add back time stamp variable
pc3a = cbind(macro[,1], pc3)

ggplot(pc3a,aes(x=time,y=PC1)) + geom_line() # Level, trend factor (positive)
ggplot(pc3a,aes(x=time,y=-PC2)) + geom_line() # Housing factor (negative)
ggplot(pc3a,aes(x=time,y=PC3)) + geom_line() # Hours factor (positive)

pc3.month = ts(pc3a[,-1], start=c(1990,1), frequency=12)
pc3.qtr = aggregate(pc3.month, nfrequency=4,mean) 
plot(pc3.qtr)

ggAcf(pc3[,3],lag=60)

# FRED_API_KEY=your_new_key
#fredr_set_key(Sys.getenv("FRED_API_KEY"))
fredr_set_key("491105751b9f9553cde56be27af8dd4f")

gdp_raw <- fredr_series_observations(
  series_id = "GDPC1",
  observation_start = as.Date("1990-01-01"),
  observation_end = Sys.Date()
)

gdp_df <- data.frame(
  date = as.Date(gdp_raw$date),
  gdp  = as.numeric(gdp_raw$value)
) |>
  filter(!is.na(gdp)) |>
  arrange(date)

# ------------------------------------------------------------
# 2. Give the quarterly PCs dates and create train/test sets
# ------------------------------------------------------------

# pc3.qtr should be the quarterly time-series object from your PCA code.
# Its first row is assumed to be 1990Q1.
pc_dat <- as.data.frame(pc3.qtr)

if (ncol(pc_dat) < 3) {
  stop("pc3.qtr must contain at least three principal components.")
}

pc_dat <- pc_dat[, 1:3]
names(pc_dat) <- c("PC1", "PC2", "PC3")

pc_dat$date <- seq.Date(
  from = as.Date("1990-01-01"),
  by = "3 months",
  length.out = nrow(pc_dat)
)

cutoff <- as.Date("2023-04-01")  # 2023Q2

# Training data require both GDP and all three PCs
train <- inner_join(
  filter(gdp_df, date <= cutoff),
  filter(pc_dat, date <= cutoff),
  by = "date"
) |>
  arrange(date)

# Test data require GDP only; the VAR will forecast the PCs
test <- gdp_df |>
  filter(date > cutoff) |>
  arrange(date)

# Check that the training period is complete through 2023Q2
expected_train_dates <- seq.Date(
  from = as.Date("1990-01-01"),
  to = cutoff,
  by = "3 months"
)

if (!all(train$date == expected_train_dates) ||
    nrow(train) != length(expected_train_dates)) {
  stop(
    "Training data do not cover every quarter from 1990Q1 through 2023Q2. ",
    "Check the GDP/PC dates and whether pc3.qtr reaches 2023Q2."
  )
}

if (nrow(test) == 0) {
  stop("No GDP observations were found after 2023Q2.")
}

h <- nrow(test)
pc_names <- c("PC1", "PC2", "PC3")

cat("Training:", format(min(train$date), "%Y-%m"), "to",
    format(max(train$date), "%Y-%m"), "\n")
cat("Test:", format(min(test$date), "%Y-%m"), "to",
    format(max(test$date), "%Y-%m"), "\n")
cat("Forecast horizon:", h, "quarters\n")

# ------------------------------------------------------------
# 3. DFM-style model: GDP ~ 3 PCs; VAR(6) forecasts the PCs
# ------------------------------------------------------------

fit_dfm <- lm(gdp ~ PC1 + PC2 + PC3, data = train)

var_fit <- VAR(
  train[, pc_names],
  p = 6,
  type = "both"
)

var_fcst <- predict(var_fit, n.ahead = h)

pc_fcst <- as.data.frame(
  setNames(
    lapply(pc_names, function(pc) {
      var_fcst$fcst[[pc]][, "fcst"]
    }),
    pc_names
  )
)

dfm_fcst <- as.numeric(
  predict(fit_dfm, newdata = pc_fcst)
)

# ------------------------------------------------------------
# 4. ARIMA model, fitted to training GDP only
# ------------------------------------------------------------

gdp_train_ts <- ts(
  train$gdp,
  start = c(1990, 1),
  frequency = 4
)

arima_fit <- auto.arima(gdp_train_ts)
arima_fcst <- as.numeric(
  forecast(arima_fit, h = h)$mean
)

# ------------------------------------------------------------
# 5. StructTS models, also fitted to training GDP only
# ------------------------------------------------------------

level_fit <- stats::StructTS(gdp_train_ts, type = "level")
level_fcst <- as.numeric(
  forecast(level_fit, h = h)$mean
)

trend_fit <- stats::StructTS(gdp_train_ts, type = "trend")
trend_fcst <- as.numeric(
  forecast(trend_fit, h = h)$mean
)

# ------------------------------------------------------------
# 6. Compare test-set RMSEs (smaller is better)
# ------------------------------------------------------------

calc_rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2, na.rm = TRUE))
}

rmse_results <- data.frame(
  Model = c(
    "DFM: 3 PCs + VAR(6)",
    "ARIMA: auto.arima",
    "StructTS: level",
    "StructTS: trend"
  ),
  RMSE = c(
    calc_rmse(test$gdp, dfm_fcst),
    calc_rmse(test$gdp, arima_fcst),
    calc_rmse(test$gdp, level_fcst),
    calc_rmse(test$gdp, trend_fcst)
  )
) |>
  arrange(RMSE)

print(rmse_results, row.names = FALSE)
cat("\nBest model by test RMSE:", rmse_results$Model[1], "\n")

# ------------------------------------------------------------
# 7. Optional: plot actual GDP and the four test-period forecasts
# ------------------------------------------------------------

plot_df <- data.frame(
  date = test$date,
  Actual = test$gdp,
  DFM = dfm_fcst,
  ARIMA = arima_fcst,
  StructTS_level = level_fcst,
  StructTS_trend = trend_fcst
)

forecast_long <- pivot_longer(
  plot_df,
  cols = -c(date, Actual),
  names_to = "Model",
  values_to = "Forecast"
)

ggplot() +
  geom_line(
    data = plot_df,
    aes(x = date, y = Actual, color = "Actual"),
    linewidth = 1
  ) +
  geom_point(
    data = plot_df,
    aes(x = date, y = Actual, color = "Actual"),
    size = 2
  ) +
  geom_line(
    data = forecast_long,
    aes(x = date, y = Forecast, color = Model, group = Model),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  labs(
    title = "Actual GDP and forecasts in the test period",
    x = "Quarter",
    y = "Real GDP (GDPC1)",
    color = "Series"
  ) +
  theme_minimal()

# full plot
actual_df <- rbind(
  train[, c("date", "gdp")],
  test[, c("date", "gdp")]
)

actual_df <- actual_df[order(actual_df$date), ]
# Forecasts over the test period
plot_df <- data.frame(
  date = test$date,
  DFM = dfm_fcst,
  ARIMA = arima_fcst,
  StructTS_level = level_fcst,
  StructTS_trend = trend_fcst
)

forecast_long <- pivot_longer(
  plot_df,
  cols = -date,
  names_to = "Model",
  values_to = "Forecast"
)

ggplot() +
  geom_line(
    data = actual_df,
    aes(x = date, y = gdp, color = "Actual GDP"),
    linewidth = 0.9
  ) +
  geom_line(
    data = forecast_long,
    aes(x = date, y = Forecast, color = Model, group = Model),
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_vline(
    xintercept = as.numeric(as.Date("2023-07-01")),
    linetype = "dotted",
    color = "gray40"
  ) +
  labs(
    title = "GDP: Training and Test Data with Forecasts",
    subtitle = "Dotted line marks the start of the test period (2023Q3)",
    x = "Quarter",
    y = "Real GDP (GDPC1)",
    color = "Series"
  ) +
  theme_minimal()
