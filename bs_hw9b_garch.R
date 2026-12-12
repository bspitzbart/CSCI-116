######################################################################################################
# # # H09 - Part B
# Brad Spitzbart
# CSCI-E-116 11/18/2026
# Created from H10a_garch.R and GPT-6 Luna
# H10a: Time-Varying Volatility Model
# By William Yu, UCLA Anderson Forecast
# 11/12/2025
# Reference: https://faculty.washington.edu/ezivot/econ589/Introduction_to_the_rugarch_package.pdf
# https://cran.r-project.org/web/packages/rugarch/rugarch.pdf
###################################################################################################### 
library(quantmod)
library(rugarch)
library(forecast) 
library(xts)
 
# Download all available daily TSLA data from Yahoo Finance
getSymbols("TSLA", src = "yahoo")

# Adjusted-close daily log returns, in percent
tsla_returns <- 100 * diff(log(Ad(TSLA)))
tsla_returns <- na.omit(tsla_returns)
y <- as.numeric(tsla_returns)

# Common GARCH(1,1) variance specification and normal errors.
# Model 1: no mean equation
spec1 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(0, 0), include.mean = FALSE),
  distribution.model = "norm"
)

# Model 2: ARMA(1,1) mean equation
spec2 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(armaOrder = c(1, 1), include.mean = TRUE),
  distribution.model = "norm"
)

# Model 3: ARMA(1,1) mean equation plus GARCH-in-mean term
# archpow = 1 means conditional standard deviation enters the mean.
spec3 <- ugarchspec(
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  mean.model = list(
    armaOrder = c(1, 1),
    include.mean = TRUE,
    archm = TRUE,
    archpow = 1
  ),
  distribution.model = "norm"
)

# Fit all models using the same return sample
fit1 <- ugarchfit(spec = spec1, data = y, solver = "hybrid")
fit2 <- ugarchfit(spec = spec2, data = y, solver = "hybrid")
fit3 <- ugarchfit(spec = spec3, data = y, solver = "hybrid")

fits <- list(
  "GARCH(1,1), no mean" = fit1,
  "GARCH(1,1) + ARMA(1,1)" = fit2,
  "GARCH(1,1)-in-mean + ARMA(1,1)" = fit3
)

# Check that each model converged
convergence <- sapply(fits, function(f) f@fit$convergence)
print(convergence)   # 0 indicates successful convergence

# Compare information criteria; lower is better
comparison <- data.frame(
  Model = names(fits),
  AIC = sapply(fits, function(f) as.numeric(infocriteria(f)[1])),
  BIC = sapply(fits, function(f) as.numeric(infocriteria(f)[2]))
)

comparison <- comparison[order(comparison$AIC), ]
print(comparison)

# Choose the lowest-AIC model as the best in-sample model
best_model <- comparison$Model[1]
cat("\nBest model by AIC:", best_model, "\n")

# Show estimated coefficients for each model
lapply(fits, coef)

# Forecast conditional variance for the next 100 trading days
forecasts <- lapply(fits, function(f) ugarchforecast(f, n.ahead = 100))

variance_table <- data.frame(
  TradingDay = 1:100,
  GARCH_no_mean = as.numeric(sigma(forecasts[[1]])^2),
  GARCH_ARMA11 = as.numeric(sigma(forecasts[[2]])^2),
  GARCH_in_mean_ARMA11 = as.numeric(sigma(forecasts[[3]])^2)
)

# Print all 100 forecast rows for copying and pasting
print(variance_table, row.names = FALSE, digits = 8)

# Optional: save a copy as a CSV file
write.csv(variance_table, "TSLA_GARCH_next_100_variances.csv",
          row.names = FALSE)

# Optional: tab-separated output for easy copying into Excel
write.table(variance_table, file = "", sep = "\t",
            row.names = FALSE, quote = FALSE)

# plot
library(zoo)

# Assumes tsla_returns and fits are from the previous code.
# tsla_returns is in percent; variance is therefore percent-squared.
y <- as.numeric(tsla_returns)
dates <- as.Date(index(tsla_returns))

n_hist <- min(365, length(y))
hist_idx <- (length(y) - n_hist + 1):length(y)
x_hist <- seq(-n_hist + 1, 0)

# 21-trading-day rolling average of squared returns (variance proxy)
realized_var <- zoo::rollapply(
  y^2, width = 21, FUN = mean, align = "right", fill = NA
)

actual_df <- data.frame(
  x = x_hist,
  variance = tail(realized_var, n_hist)
)

model_names <- names(fits)

# Historical conditional variances from each fitted model
history_df <- do.call(rbind, lapply(model_names, function(model) {
  variance <- as.numeric(sigma(fits[[model]]))^2
  
  data.frame(
    x = x_hist,
    variance = tail(variance, n_hist),
    Model = model,
    Period = "Historical fit"
  )
}))

# Forecast conditional variances for the next 100 trading days
forecast_df <- do.call(rbind, lapply(model_names, function(model) {
  fc <- ugarchforecast(fits[[model]], n.ahead = 100)
  
  data.frame(
    x = 1:100,
    variance = as.numeric(sigma(fc))^2,
    Model = model,
    Period = "Forecast"
  )
}))

# Label the historical window with its actual date range
start_date <- min(dates[hist_idx])
end_date <- max(dates[hist_idx])

ggplot() +
  geom_line(
    data = actual_df,
    aes(x = x, y = variance),
    color = "gray55",
    linewidth = 0.6,
    na.rm = TRUE
  ) +
  geom_line(
    data = history_df,
    aes(x = x, y = variance, color = Model),
    linewidth = 0.7
  ) +
  geom_line(
    data = forecast_df,
    aes(x = x, y = variance, color = Model, linetype = Period),
    linewidth = 0.9
  ) +
  geom_vline(xintercept = 0, linetype = "dotted", color = "black") +
  scale_color_brewer(palette = "Dark2") +
  scale_linetype_manual(values = c("Historical fit" = "solid",
                                   "Forecast" = "dashed")) +
  scale_x_continuous(
    breaks = c(-n_hist + 1, 0, 1, 25, 50, 75, 100),
    labels = c(as.character(start_date), as.character(end_date),
               "+1", "+25", "+50", "+75", "+100")
  ) +
  labs(
    title = "TSLA GARCH Conditional Variance and Forecasts",
    subtitle = paste(
      "Gray: 21-day rolling squared-return average | Historical window:",
      start_date, "to", end_date
    ),
    x = "Historical dates and forecast horizon (trading days)",
    y = "Conditional variance (percent-squared)",
    color = "Model",
    linetype = NULL
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")

