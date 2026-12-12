######################################################################################################
# # H09 - Part A
# Brad Spitzbart
# CSCI-E-116 11/18/2026
# Created from H09c_rolling.R and GPT-6 Luna
# # H09c: Rolling
# By William Yu, UCLA Anderson Forecast
# 4/8/2025
# https://www.rdocumentation.org/packages/zoo/versions/1.8-11/topics/rollapply
###################################################################################################### 
library(dplyr)
library(ggplot2)
library(tseries) 
library(quantmod) 
library(forecast) 
library(readxl)
library(zoo)

setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Week10/")
df <- read_excel("ie_data.xlsx")

# Use the same rows for every model so the comparisons are fair
dat <- df[complete.cases(df[, c("return", "cape", "trcape", "ecy")]), ]
df <- dat  # save original

# Convert percentage columns to proportions:
# "4.54%" becomes 0.0454; numeric Excel percentages are handled too.
to_proportion <- function(x) {
  if (is.character(x)) {
    as.numeric(gsub("%", "", x, fixed = TRUE)) / 100
  } else {
    x <- as.numeric(x)
    x[abs(x) > 1] <- x[abs(x) > 1] / 100
    x
  }
}

# visual check for stationarity
plot(dat$return)
plot(dat$trcape)
plot(dat$cape)
plot(dat$ecy)

dat$return <- to_proportion(dat$return)
dat$ecy    <- to_proportion(dat$ecy)
dat$cape   <- as.numeric(dat$cape)
dat$trcape <- as.numeric(dat$trcape)

m1 <- lm(return ~ cape, data = dat)
m2 <- lm(return ~ trcape, data = dat)
m3 <- lm(return ~ ecy, data = dat)
m4 <- lm(return ~ trcape + ecy, data = dat)

summary(m1)
summary(m2)
summary(m3)
summary(m4)

models <- list(Model1 = m1, Model2 = m2, Model3 = m3, Model4 = m4)

comparison <- data.frame(
  Model = names(models),
  R_squared = sapply(models, function(m) summary(m)$r.squared),
  Adjusted_R_squared = sapply(models, function(m) summary(m)$adj.r.squared),
  AIC = sapply(models, AIC),
  RMSE = sapply(models, function(m) sqrt(mean(residuals(m)^2)))
)

comparison[order(comparison$AIC), ]

# Part 2
# Interpret YYYY.MM, including Excel's numeric 1881.1 for October 1881
date_num <- as.numeric(df$date)
year  <- floor(date_num)
month <- round((date_num - year) * 100)

if (any(month < 1 | month > 12)) {
  stop("Could not interpret one or more values in the date column.")
}

df$date <- as.Date(sprintf("%04d-%02d-01", year, month))

# Convert percentage columns to proportions:
# "4.54%" or 4.54 becomes 0.0454; an Excel percentage value 0.0454 stays 0.0454.
to_proportion <- function(x) {
  if (is.character(x)) {
    has_percent <- grepl("%", x, fixed = TRUE)
    value <- as.numeric(gsub("%", "", x, fixed = TRUE))
    value[has_percent] <- value[has_percent] / 100
    value[!has_percent & abs(value) > 1] <-
      value[!has_percent & abs(value) > 1] / 100
    value
  } else {
    value <- as.numeric(x)
    value[abs(value) > 1] <- value[abs(value) > 1] / 100
    value
  }
}

df$return <- to_proportion(df$return)
df$ecy    <- to_proportion(df$ecy)
df$cape   <- as.numeric(df$cape)
df$trcape <- as.numeric(df$trcape)

# Keep the requested period and use the same complete observations for all models
dat <- df[df$date >= as.Date("1881-01-01") &
            df$date <= as.Date("2014-03-01"), ]
dat <- dat[order(dat$date), ]

vars <- c("return", "cape", "trcape", "ecy")
dat <- dat[complete.cases(dat[, vars]), ]

train <- dat[dat$date <= as.Date("1999-12-01"), ]
test  <- dat[dat$date >= as.Date("2000-01-01") &
               dat$date <= as.Date("2014-03-01"), ]

# These checks confirm the expected monthly sample sizes
stopifnot(nrow(train) == 1428)
stopifnot(nrow(test) == 171)

# Estimate rolling coefficients and make one-month-ahead predictions
rolling_forecast <- function(data, predictors, window = 1428) {
  formula <- as.formula(
    paste("return ~", paste(predictors, collapse = " + "))
  )
  
  # Include only variables used by this model
  model_data <- data[, c("return", predictors)]
  z <- zoo(model_data, order.by = data$date)
  
  # Coefficients are indexed by the last month in each estimation window
  coef_roll <- rollapply(
    z,
    width = window,
    align = "right",
    by.column = FALSE,
    fill = NA_real_,
    FUN = function(w) {
      w <- as.data.frame(w)
      as.numeric(coef(lm(formula, data = w)))
    }
  )
  
  coef_roll <- as.matrix(coef_roll)
  colnames(coef_roll) <- names(coef(lm(formula, data = train)))
  
  # Shift coefficients one month forward: coefficients through t-1
  # are used to predict return in month t.
  coef_lag <- rbind(
    rep(NA_real_, ncol(coef_roll)),
    coef_roll[-nrow(coef_roll), , drop = FALSE]
  )
  colnames(coef_lag) <- colnames(coef_roll)
  
  test_rows <- which(data$date >= as.Date("2000-01-01") &
                       data$date <= as.Date("2014-03-01"))
  
  x_formula <- as.formula(
    paste("~", paste(predictors, collapse = " + "))
  )
  X <- model.matrix(x_formula, data = data[test_rows, ])
  X <- X[, colnames(coef_lag), drop = FALSE]
  
  predictions <- rowSums(
    X * coef_lag[test_rows, , drop = FALSE]
  )
  
  data.frame(
    date = data$date[test_rows],
    actual = data$return[test_rows],
    predicted = predictions
  )
}

predictions <- list(
  Model1 = rolling_forecast(dat, "cape"),
  Model2 = rolling_forecast(dat, "trcape"),
  Model3 = rolling_forecast(dat, "ecy"),
  Model4 = rolling_forecast(dat, c("trcape", "ecy"))
)

# Test-set RMSE; returns are in proportions, so multiply by 100
# for RMSE in percentage points.
rmse <- sapply(predictions, function(p) {
  sqrt(mean((p$actual - p$predicted)^2))
})

results <- data.frame(
  Model = names(rmse),
  RMSE = as.numeric(rmse),
  RMSE_percentage_points = 100 * as.numeric(rmse)
)

results <- results[order(results$RMSE), ]
print(results)

cat("\nSmallest test-set RMSE:", results$Model[1],
    "with RMSE =", results$RMSE[1],
    "(", results$RMSE_percentage_points[1],
    "percentage points )\n")

# full plot
# Combine the four model forecasts
forecast_plot <- do.call(rbind, lapply(names(predictions), function(model) {
  data.frame(
    date = predictions[[model]]$date,
    predicted = predictions[[model]]$predicted,
    Model = model
  )
}))

# Show forecasts from 1980 onward (with the current split, they begin in 2000)
forecast_plot <- forecast_plot[
  forecast_plot$date >= as.Date("1980-01-01"), ]

# Actual returns from 1980 onward
actual_plot <- dat[
  dat$date >= as.Date("1980-01-01"),
  c("date", "return")
]

ggplot() +
  geom_line(
    data = actual_plot,
    aes(x = date, y = return, color = "Actual return"),
    linewidth = 0.5
  ) +
  geom_line(
    data = forecast_plot,
    aes(x = date, y = predicted, color = Model),
    linewidth = 0.7
  ) +
  geom_vline(
    xintercept = as.numeric(as.Date("2000-01-01")),
    linetype = "dashed",
    color = "gray40"
  ) +
  scale_color_manual(values = c(
    "Actual return" = "black",
    "Model1" = "#E41A1C",
    "Model2" = "#377EB8",
    "Model3" = "#4DAF4A",
    "Model4" = "#984EA3"
  )) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x, 1), "%")) +
  scale_x_date(date_breaks = "5 years", date_labels = "%Y") +
  labs(
    title = "Actual Returns and Four Rolling Model Forecasts",
    subtitle = "Actual returns shown from 1980; test forecasts begin in 2000",
    x = NULL,
    y = "Return",
    color = NULL
  ) +
  theme_minimal() +
  theme(
    legend.position = "bottom",
    axis.text.x = element_text(angle = 45, hjust = 1)
  )

# individual plots
# Combine the four model prediction data frames
pred_plot <- do.call(rbind, lapply(names(predictions), function(model) {
  data.frame(predictions[[model]], Model = model)
}))

# Order models by test-set RMSE (best first)
model_order <- results$Model[order(results$RMSE)]
pred_plot$Model <- factor(pred_plot$Model, levels = model_order)
results$Model <- factor(results$Model, levels = model_order)

# 1. Actual returns vs. rolling forecasts
p_forecasts <- ggplot(pred_plot, aes(x = date)) +
  geom_line(aes(y = actual, color = "Actual"), linewidth = 0.5) +
  geom_line(aes(y = predicted, color = "Forecast"), linewidth = 0.5) +
  facet_wrap(~ Model, ncol = 2) +
  scale_color_manual(values = c("Actual" = "black", "Forecast" = "blue")) +
  scale_y_continuous(labels = function(x) paste0(round(100 * x, 1), "%")) +
  labs(
    title = "Rolling forecasts vs. actual returns",
    subtitle = "Test period: January 2000–March 2014",
    x = NULL, y = "Return", color = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

# 2. Test-set RMSE (lower is better)
p_rmse <- ggplot(results, aes(x = Model, y = RMSE_percentage_points)) +
  geom_col(fill = "steelblue") +
  geom_text(
    aes(label = sprintf("%.2f", RMSE_percentage_points)),
    vjust = -0.4
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Test-set RMSE by model",
    x = NULL, y = "RMSE (percentage points)"
  ) +
  theme_minimal()

p_forecasts
p_rmse

