######################################################################################################
# H10
# Brad Spitzbart
# CSCI-E-116 12/02/2026
# Created from H11a_cointegration.R and GPT-6 Luna
# H11a: Cointegration
# By William Yu, UCLA Anderson Forecast
# 11/16/2025
# Reference: https://www.econometrics-with-r.org/16.3-cointegration.html
###################################################################################################### 
library(AER)
library(dynlm)
library(quantmod)
library(vars)
#library(fGARCH)
library(scales)
library(urca)
library(lubridate)
library(xts)
library(fredr) 
library(lmtest)
library(sandwich)

setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Week11/")
#fredr_set_key("")

# Import from FRED
getSymbols("MORTGAGE30US", src = "FRED")
getSymbols("DGS10",        src = "FRED")

# Monthly averages
TB10YS <- apply.monthly(MORTGAGE30US, mean, na.rm = TRUE)
M30MS <- apply.monthly(DGS10,        mean, na.rm = TRUE)
TSpread = M30MS - TB10YS

# Align the series and keep observations from April 1971 onward
dat <- merge(M30MS, TB10YS, join = "inner")
colnames(dat) <- c("m30", "t10")
dat <- dat["1971-04/"]
dat <- na.omit(dat)

# Error-correction spread specified in the question
dat$ec <- dat$m30 - dat$t10

start(dat)
head(dat)
acf(TB10YS,lag.max=60)
acf(M30MS,lag.max=60)
acf(TSpread,lag.max=60)

plot(merge(as.zoo(TB10YS), as.zoo(M30MS)), 
     plot.type = "single", 
     lty = c(2, 1),
     lwd = 2,
     xlab = "Date",
     ylab = "Percent per annum",
     ylim = c(-5, 17),
     main = "Interest Rates")

# add the term spread series
lines(as.zoo(TSpread), 
      col = "steelblue",
      lwd = 2,
      xlab = "Date",
      ylab = "Percent per annum",
      main = "Term Spread")

# add horizontal line add 0
abline(0, 0)

# add a legend
legend("topright", 
       legend = c("TB10YS", "M30MS", "Term Spread"),
       col = c("black", "black", "steelblue"),
       lwd = c(2, 2, 2),
       lty = c(2, 1, 1))

# test for nonstationarity of 3-month treasury bills using ADF test
urtest01 = ur.df(M30MS, lags = 6, selectlags = "AIC", type = "drift")
summary(urtest01)
# nonstationary

# test for nonstationarity of 10-year treasury bonds using ADF test
urtest02 = ur.df(TB10YS, lags = 6, selectlags = "AIC", type = "drift")
summary(urtest02)
# nonstationary

# test for nonstationarity of 3-month treasury bills using DF-GLS test
urtest03 = ur.ers(M30MS, lag.max = 6, model = "trend")
summary(urtest03)
# nonstationary

# test for nonstationarity of 10-year treasury bonds using DF-GLS test
urtest04 = ur.ers(TB10YS, lag.max = 6, model = "trend")
summary(urtest04)
# nonstationary

# Fail to reject the null hypothesis that the variable is nonstationary.
#Value of test-statistic is: -2.9461 
#
#Critical values of DF-GLS are:
#  1pct  5pct 10pct
#critical values -2.58 -1.94 -1.62


# test if term spread is stationary (cointegration of interest rates) using ADF
urtest05 = ur.df((M30MS - TB10YS), lags = 6, selectlags = "AIC", type = "none")
summary(urtest05)
# Stationary

# test if term spread is stationary (cointegration of interest rates) using DF-GLS test
urtest06 = ur.ers((M30MS - TB10YS), lag.max = 6, model = "constant")
summary(urtest06)

# ADF shows we can reject the null hypothesis so the spread IS stationary
#Value of test-statistic is: -0.63 
#
#Critical values for test statistics: 
#  1pct  5pct 10pct
#tau1 -2.58 -1.95 -1.62

# DF-GLS is close, but not able to reject
#Value of test-statistic is: -2.9461 
#
#Critical values of DF-GLS are:
#  1pct  5pct 10pct
#critical values -2.58 -1.94 -1.62


##
## Vector Error Correction Model (VECM)
##
VECM_ECT = M30MS- TB10YS
colnames(VECM_ECT)=c("VECM_ECT")
colnames(TB10YS)=c("TB10YS")
colnames(M30MS)=c("M30MS")

vecm_ect=ts(VECM_ECT,frequency=12, start=c(1962,1))
tb10ys=ts(TB10YS,frequency=12, start=c(1962,1))
m30ms=ts(M30MS,frequency=12, start=c(1962,1))

# Not a good model because both series ar nonstationary
eq00 = dynlm(tb10ys ~ m30ms) 
coeftest(eq00, vcov. = NeweyWest(eq00, prewhite = F, adjust = T))

# estimate both equations of the VECM using 'dynlm()'
eq01 = dynlm(d(tb10ys) ~ L(d(m30ms), 1:3) + L(d(tb10ys), 1:3) + L(vecm_ect,1))
eq02 = dynlm(d(m30ms) ~ L(d(m30ms), 1:3) + L(d(tb10ys), 1:3) + L(vecm_ect,1))

# coefficient summaries using HAC standard errors
coeftest(eq01, vcov. = NeweyWest(eq01, prewhite = F, adjust = T))
coeftest(eq02, vcov. = NeweyWest(eq02, prewhite = F, adjust = T))


