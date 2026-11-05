########################################################################## 
# H07
# Dynamic Factor Model (DFM) vs ARIMA
# Brad Spitzbart
# CSCI-E-116 11/04/2026
# Created from H07b_dfactor.R and GPT-6 Luna
##########################################################################
library(readxl)  
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(mice)
library(tseries) 
library(xts)
library(fredr) 
library(forecast) 
library(vars)
library(lmtest)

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
pc5 = macro2$x[,1:5] # The first 5 PCs
# Add back time stamp variable
pc5a = cbind(macro[,1], pc5)

ggplot(pc5a,aes(x=time,y=PC1)) + geom_line() # Level, trend factor (positive)
ggplot(pc5a,aes(x=time,y=-PC2)) + geom_line() # Housing factor (negative)
ggplot(pc5a,aes(x=time,y=PC3)) + geom_line() # Hours factor (positive)
ggplot(pc5a,aes(x=time,y=PC4)) + geom_line() # Goods factor (positive)
ggplot(pc5a,aes(x=time,y=PC5)) + geom_line() # Other factor (positive)

pc5.month = ts(pc5a[,-1], start=c(1990,1), frequency=12)
pc5.qtr = aggregate(pc5.month, nfrequency=4,mean) 
plot(pc5.qtr)

ggAcf(pc5[,3],lag=60)

fredr_set_key("491105751b9f9553cde56be27af8dd4f")
x = fredr_series_observations("GDPC1"); GDPC1 = xts(x$value, order.by = x$date)  
gdp = GDPC1['1990-01-01/2023-04-01']
data = data.frame(gdp,pc5.qtr)

fit01 = lm(gdp~.,data)
summary(fit01)
checkresiduals(fit01)

gdp_arima = auto.arima(gdp)
fcst_arima = forecast(gdp_arima)
par(mfrow = c(1, 1))
plot(fcst_arima)
rmse_arima = sqrt(mean(residuals(gdp_arima)^2, na.rm = TRUE))
cat("ARIMA RMSE:", rmse_arima, "\n")
##
## Turn PC/Factor into dynamic
##

# ARIMA Method
pc1.arima = auto.arima(pc5.qtr[,1]); plot(forecast(pc1.arima))
pc1.arima
pc2.arima = auto.arima(pc5.qtr[,2]); plot(forecast(pc2.arima))
pc3.arima = auto.arima(pc5.qtr[,3]); plot(forecast(pc3.arima))
pc4.arima = auto.arima(pc5.qtr[,4]); plot(forecast(pc4.arima))
pc5.arima = auto.arima(pc5.qtr[,5]); plot(forecast(pc5.arima))

macro_lf5 = as.data.frame(macro2$rotation[,1:5])
macro_pc5 = as.data.frame(macro2$x[,1:5])

# VAR Method
# Select the lag of VAR model
VARselect(pc5.qtr, lag=20, type="both") # Not good.

# Model with 4 lag
var01 = VAR(pc5.qtr, p=4, type="both")  
summary(var01)

fcast01 = predict(var01, n.ahead = 12, ci=0.95)
fcast01
plot(fcast01)

#simple comparison
# Assemble GDP and quarterly PCs; assumes they refer to the same quarters
pc_dat <- as.data.frame(pc5.qtr)
names(pc_dat) <- paste0("PC", 1:5)

dat <- data.frame(
  gdp = as.numeric(gdp),
  pc_dat
)

stopifnot(nrow(dat) == nrow(pc_dat), nrow(dat) > 4)

# Hold out the last 4 quarters
n <- nrow(dat)
train <- dat[1:(n - 4), ]
test  <- dat[(n - 3):n, ]

pc_names <- paste0("PC", 1:5)

# DFM regression, estimated on the training sample
fit01 <- lm(gdp ~ PC1 + PC2 + PC3 + PC4 + PC5, data = train)

# VAR(4), type = "both", estimated on training PCs
var01 <- VAR(train[, pc_names], p = 4, type = "both")
summary(var01)

# Forecast the five PCs for the 4-quarter test period
fcast01 <- predict(var01, n.ahead = 4, ci = 0.95)
plot(fcast01)

# Extract forecasts into a 4-by-5 data frame
pc_fcst <- as.data.frame(
  setNames(
    lapply(pc_names, function(pc) fcast01$fcst[[pc]][, "fcst"]),
    pc_names
  )
)

# Forecast GDP using the forecast PCs and the training-sample regression
dfm_fcst <- as.numeric(predict(fit01, newdata = pc_fcst))

# Test-set DFM RMSE
rmse_dfm <- sqrt(mean((test$gdp - dfm_fcst)^2))

# GDP ARIMA baseline, also fit only on the training sample
gdp_train <- ts(train$gdp, frequency = 4)
gdp_arima <- auto.arima(gdp_train)
arima_fcst <- as.numeric(forecast(gdp_arima, h = 4)$mean)

rmse_arima <- sqrt(mean((test$gdp - arima_fcst)^2))

cat("DFM test RMSE:", rmse_dfm, "\n")
cat("ARIMA test RMSE:", rmse_arima, "\n")

# fancy plot
n_train <- nrow(train)
n_test  <- nrow(test)

x_train <- seq_len(n_train)
x_test  <- n_train + seq_len(n_test)

# DFM forecast and approximate 95% prediction intervals
dfm_pi <- predict(
  fit01,
  newdata = pc_fcst,
  interval = "prediction",
  level = 0.95
)

# ARIMA forecast and 95% prediction intervals
arima_obj <- forecast(gdp_arima, h = 4, level = 95)
# Include all plotted values and interval bounds when setting the y-axis
all_y <- c(
  train$gdp, test$gdp,
  dfm_pi[, "lwr"], dfm_pi[, "upr"],
  arima_obj$lower[, 1], arima_obj$upper[, 1]
)
ylim <- range(all_y, finite = TRUE)
padding <- if (diff(ylim) == 0) 1 else 0.05 * diff(ylim)
ylim <- ylim + c(-padding, padding)

old_par <- par(no.readonly = TRUE)
par(mar = c(5, 4, 4, 11), xpd = NA)  # room for legend outside the plot

plot(x_train, train$gdp,
     type = "l", lwd = 2, col = "black",
     xlim = c(1, n_train + n_test), ylim = ylim,
     xlab = "Quarter index", ylab = "GDPC1",
     main = "GDP: training data and test-period forecasts")

# Actual test data
lines(x_test, test$gdp, type = "o", pch = 16, lwd = 2, col = "black")

# DFM forecast and 95% prediction intervals
lines(x_test, dfm_pi[, "fit"], type = "o", pch = 17, lwd = 2, col = "blue")
arrows(x_test, dfm_pi[, "lwr"], x_test, dfm_pi[, "upr"],
       angle = 90, code = 3, length = 0.06, col = "blue")

# ARIMA forecast and 95% prediction intervals
lines(x_test, as.numeric(arima_obj$mean),
      type = "o", pch = 15, lwd = 2, col = "red")
arrows(x_test, arima_obj$lower[, 1], x_test, arima_obj$upper[, 1],
       angle = 90, code = 3, length = 0.06, col = "red")

abline(v = n_train + 0.5, lty = 2, col = "gray50")

legend("bottomright", inset = c(-0.72, 0), xjust = 0,
       legend = c("Training GDP", "Actual test GDP",
                  "DFM forecast (95% interval)",
                  "ARIMA forecast (95% interval)"),
       col = c("black", "black", "blue", "red"),
       pch = c(NA, 16, 17, 15),
       lty = c(1, NA, 1, 1), lwd = 2, bty = "n")

#zoom plot
x_min <- 121
n_train <- nrow(train)
n_test  <- nrow(test)

x_train <- seq_len(n_train)
x_test  <- n_train + seq_len(n_test)

# Keep only indices > 120
i_train <- x_train > 120
i_test  <- x_test > 120

# Set y-axis limits using only the displayed data and intervals
all_y <- c(
  train$gdp[i_train], test$gdp[i_test],
  dfm_pi[i_test, "lwr"], dfm_pi[i_test, "upr"],
  arima_obj$lower[i_test, 1], arima_obj$upper[i_test, 1]
)
ylim <- range(all_y, finite = TRUE)
padding <- if (diff(ylim) == 0) 1 else 0.05 * diff(ylim)
ylim <- ylim + c(-padding, padding)

old_par <- par(no.readonly = TRUE)
par(mar = c(5, 4, 4, 11), xpd = NA)

plot(x_train[i_train], train$gdp[i_train],
     type = "l", lwd = 2, col = "black",
     xlim = c(x_min, n_train + n_test), ylim = ylim,
     xlab = "Quarter index", ylab = "GDPC1",
     main = "GDP: training data and test-period forecasts")

lines(x_test[i_test], test$gdp[i_test],
      type = "o", pch = 16, lwd = 2, col = "black")

lines(x_test[i_test], dfm_pi[i_test, "fit"],
      type = "o", pch = 17, lwd = 2, col = "blue")
arrows(x_test[i_test], dfm_pi[i_test, "lwr"],
       x_test[i_test], dfm_pi[i_test, "upr"],
       angle = 90, code = 3, length = 0.06, col = "blue")

lines(x_test[i_test], as.numeric(arima_obj$mean)[i_test],
      type = "o", pch = 15, lwd = 2, col = "red")
arrows(x_test[i_test], arima_obj$lower[i_test, 1],
       x_test[i_test], arima_obj$upper[i_test, 1],
       angle = 90, code = 3, length = 0.06, col = "red")

abline(v = n_train + 0.5, lty = 2, col = "gray50")

legend("bottomright", inset = c(-0.72, 0), xjust = 0,
       legend = c("Training GDP", "Actual test GDP",
                  "DFM forecast (95% interval)",
                  "ARIMA forecast (95% interval)"),
       col = c("black", "black", "blue", "red"),
       pch = c(NA, 16, 17, 15),
       lty = c(1, NA, 1, 1), lwd = 2, bty = "n")

par(old_par)  # restore graphics settings