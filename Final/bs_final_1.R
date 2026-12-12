################################################################### 
# Final
# Brad Spitzbart
# 12/17/2026
################################################################### 
library(forecast)

setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Final")

# Read the file, skipping its metadata
lines <- readLines("CPU_Hours_Total.csv", warn = FALSE)
header_line <- which(grepl("^Day,", trimws(lines)))[1]

if (is.na(header_line)) {
  stop("Couldn't find the data header beginning with 'Day,'.")
}

dat <- read.csv(
  text = paste(lines[header_line:length(lines)], collapse = "\n"),
  check.names = FALSE
)

# Clean and prepare the columns
names(dat) <- c("date", "cpu_hours")
dat$date <- as.Date(dat$date)
dat$cpu_hours <- as.numeric(dat$cpu_hours)
dat <- dat[complete.cases(dat), ]

# Trend measured in days since the first observation
dat$trend <- as.numeric(dat$date - min(dat$date))
dat$weekday <- factor(weekdays(dat$date))

fit_trend <- lm(cpu_hours ~ trend, data = dat)
summary(fit_trend)

#plot
plot(dat$date, dat$cpu_hours,
     xlab = "Date", ylab = "CPU hours",
     main = "Daily CPU hours with linear trend")
abline(fit_trend, col = "red", lwd = 2)

# OLS: linear trend plus weekday effects
fit_days <- lm(cpu_hours ~ trend + weekday, data = dat)
summary(fit_days)

# Ensure observations are in date order
dat <- dat[order(dat$date), ]

plot(dat$date, dat$cpu_hours,
     type = "p",
     xlab = "Date",
     ylab = "CPU hours",
     main = "Daily CPU hours with OLS fit")

lines(dat$date, fitted(fit_days), col = "red", lwd = 2)

legend("topright",
       legend = c("Observed", "OLS fitted"),
       col = c("black", "red"),
       pch = c(1, NA),
       lty = c(NA, 1),
       lwd = c(NA, 2))


# ARIMA
install.packages("forecast")  # Run once

# dat should have Date column `date` and numeric `cpu_hours`
dat <- dat[order(dat$date), ]

# ARIMA needs equally spaced daily observations; don't silently fill gaps
if (anyDuplicated(dat$date)) stop("Duplicate dates found.")
expected_dates <- seq(min(dat$date), max(dat$date), by = "day")
if (length(dat$date) != length(expected_dates) ||
    any(dat$date != expected_dates)) {
  stop("Dates are not complete daily observations. Handle missing dates first.")
}

# Daily series with weekly seasonality
y <- ts(dat$cpu_hours, frequency = 7)

# Select and fit an ARIMA model
fit_arima <- forecast::auto.arima(
  y,
  seasonal = TRUE,
  stepwise = FALSE,
  approximation = FALSE
)

print(fit_arima)

# Forecast 365 days, with 80% and 95% prediction intervals
fc <- forecast::forecast(fit_arima, h = 365, level = c(80, 95))

future_dates <- seq(max(dat$date) + 1, by = "day", length.out = 365)

plot_range <- range(
  dat$cpu_hours,
  fc$lower[, "95%"],
  fc$upper[, "95%"],
  finite = TRUE
)

plot(dat$date, dat$cpu_hours,
     type = "n",
     xlim = range(c(dat$date, future_dates)),
     ylim = plot_range,
     xlab = "Date",
     ylab = "CPU hours",
     main = "Weekly-seasonal ARIMA forecast")

# 95% and 80% prediction intervals
polygon(c(future_dates, rev(future_dates)),
        c(fc$lower[, "95%"], rev(fc$upper[, "95%"])),
        col = adjustcolor("steelblue", alpha.f = 0.15), border = NA)
polygon(c(future_dates, rev(future_dates)),
        c(fc$lower[, "80%"], rev(fc$upper[, "80%"])),
        col = adjustcolor("steelblue", alpha.f = 0.30), border = NA)

lines(dat$date, dat$cpu_hours, col = "black")
lines(future_dates, as.numeric(fc$mean), col = "blue", lwd = 2)

legend("topleft",
       legend = c("Observed", "ARIMA forecast", "80% interval", "95% interval"),
       col = c("black", "blue", "steelblue", "steelblue"),
       lty = c(1, 1, NA, NA),
       lwd = c(1, 2, NA, NA),
       pch = c(NA, NA, 15, 15),
       pt.cex = 2,
       bty = "n")

###########
## Part A
###########
tax.df = read_excel("P02_Corporate tax.xlsx")  
head(tax.df)

eq01 = lm(ypcg ~ ctax, data=tax.df)
summary(eq01)   #R2=0.398
eq02 = lm(ypcg ~ ctax + ypc2000, data=tax.df)
summary(eq02)   #R2=0.528
eq03 = lm(ypcg ~ ctax + ypc2000 + dty + ctax*dty, data=tax.df)
summary(eq03)   #R2=0.636
eq03a = lm(ypcg ~ ypc2000 + ctax*dty, data=tax.df)
summary(eq03a)

#
# Prediction (Ans: 3.23%)
#
ctax=20
ypc2000=10000
dty=35
ypcg1=eq03$coef[[1]] + eq03$coef[[2]]*ctax + eq03$coef[[3]]*ypc2000 + eq03$coef[[4]]*dty + eq03$coef[[5]]*ctax*dty
ypcg1

# Alternative way I
input = data.frame(ctax=20, ypc2000=10000, dty=35)
ypcg1 = predict(eq03,input,interval="prediction")
ypcg1

# Alternative Way II
eq03_coef = as.matrix(eq03$coef) # 5 by 1
input = c(1, 20, 10000, 35, 20*35) # 1 by 5
ypcg1 = input %*% eq03_coef
ypcg1

#
# Plot the correlation and regression fit chart
#
plot(tax.df$ctax,tax.df$ypcg, pch=19, col="blue", xlim=c(10,45), ylim=c(-1,6),
     xlab="Average Corporate Tax Rate (%) '00-'08", ylab="Average GDP per capita Growth (%) '00-'15") 
abline(eq01, col="red", lwd=3) # add a regression line
abline(h=0, lwd=2) # add a zero line
text(tax.df[35,'ctax'], tax.df[35,'ypcg'], "USA", col="dark blue", cex=.7,pos=1)
text(tax.df[18,'ctax'], tax.df[18,'ypcg'], "Japan", col="dark blue", cex=.7, pos=4)
text(tax.df[17,'ctax'], tax.df[17,'ypcg'], "Italy", col="dark blue", cex=.7, pos=1)
text(tax.df[15,'ctax'], tax.df[15,'ypcg'], "Ireland", col="dark blue", cex=.7, pos=1)
text(tax.df[20,'ctax'], tax.df[20,'ypcg'], "Latvia", col="dark blue", cex=.7, pos=1)
grid()

# (2) Or this simple way
text(39, 0.8,"USA")
text(40, 0.6,"Japan")
text(37, -0.5,"Italy")
text(18, 4.7,"Latvia")
text(15, 2.5,"Ireland")

# (3) ggplot
library(ggplot2)
ggplot(tax.df, aes(x=ctax, y=ypcg))+
  geom_point(size = 3, color ='blue')+
  geom_line(aes(y = predict(eq01)), color="red")+
  geom_text(data=filter(tax.df, country%in%c("United States", "Japan", "Italy","Latvia", "Ireland")),
            aes(label=country))

# (4) ggplot II
library("ggrepel")
ggplot(tax.df, aes(x=ctax, y=ypcg))+
  geom_point(size = 3, color ='blue')+
  geom_line(aes(y = predict(eq01)), color="red", lwd=1.5)+
  geom_text_repel(aes(label=country), size=3)

ggplot(tax.df, aes(x=ctax, y=ypcg))+
  geom_point(size = 3, color ='blue')+
  geom_line(aes(y = predict(eq01)), color="red", lwd=1.5)+
  geom_text_repel(data=filter(tax.df, country%in%c("United States", "Japan", "Italy","Latvia", "Ireland")),
                  aes(label=country), size=3)
#
# In Search of the Best Model
#
corrplot(cor(tax.df[,-1]), type="lower")

eq04 = lm(ypcg ~ ctax*dty+ypc2000+trade, data=tax.df)
summary(eq04) #R2=0.6355
eq05 = lm(ypcg ~ ctax*dty+ypc2000+trade+ihc, data=tax.df)
summary(eq05) #R2=0.6799. 
eq06 = lm(ypcg ~ ctax*dty+ypc2000+trade+ihc+y2000, data=tax.df)
summary(eq06) #R2=0.6747
eq07 = lm(ypcg ~ ctax+dty+ypc2000+trade+ihc+y2000, data=tax.df)
summary(eq07) #R2=0.6314

plot(tax.df$ypc2000,tax.df$ypcg, pch=19)   # looks like a quadratic relationship 
plot(log(tax.df$ypc2000),tax.df$ypcg, pch=19)
eq08 = lm(ypcg ~ ctax*dty+log(ypc2000)+trade+ihc+y2000, data=tax.df)
summary(eq08) #R2=0.739.  This is the best model! 

eq08a = lm(ypcg ~ ctax*dty+log(ypc2000)+ihc, data=tax.df)
summary(eq08a) 

# An alternative way: using "regsubsets" but with no interaction variables
eq09 = regsubsets(ypcg~.-country,tax.df)
sum.eq09=summary(eq09)
sum.eq09

which.max(sum.eq09$adjr2)  
which.min(sum.eq09$cp) 
which.min(sum.eq09$bic)

coef(eq09,4)
coef(eq09,6)
eq09a = lm(ypcg ~ ctax+ypc2000+dty+trade+ihc+y2000, tax.df)
summary(eq09a) #R2=0.6314

fit01 = lm(ypcg ~ .-country, tax.df)
eq10 = stepAIC(fit01, direction="both")
summary(eq10) #R2=0.6211

###########
## Part B
###########
setwd("C:/Users/wiyu/documents/Zip08/2023 Q2 Spring_Harvard/R/")
source("H02a_crossSection.R", echo = TRUE)

covid2022 = read.csv("covid_deaths_new.csv") 
covid2022 = covid2022[,c("countyFIPS","X12.31.2022")]  # COVID119 cumulative deaths as of Dec 31, 2022
names(covid2022)=c("county", "death22")
new3 = left_join(new2, covid2022, by="county") 
new3 = new3 %>% mutate(deathp22 = 1000000*death22/population) 

model01 = lm(deathp22 ~ a85a + a7584 + a6574 + a5564 + a2034 + pdensity + pop + aindian + black + latino + asian + sparent + 
               mincome + poverty + chci + lcp + ur + disable + hi_pub  + demv + hosp + vcrime +
               commute_p + wfh + computer + p_nursehome + p_liquor + prematured + drinking  + lowbirthw, data=new3)
summary(model01) 

model05 = lm(deathp22 ~ a85a + a7584 + a6574 + a5564 + a2034 + pdensity + pop + aindian + black + latino + asian + sparent + 
               mincome + poverty + chci + lcp + ur + disable + hi_pub  + demv + hosp + vcrime +
               commute_p + wfh + computer + p_nursehome + p_liquor + prematured + drinking  + lowbirthw + statename, data=new3)
summary(model05) 

"
Model 1 Result. Dependent Var: COVID cumulative death rate on Dec 31, 2022.

              Estimate Std. Error t value Pr(>|t|)    
(Intercept)  9.194e+03  1.036e+03   8.878  < 2e-16 ***
a85a         1.802e+02  4.121e+01   4.372 1.28e-05 ***
a7584        1.967e+02  3.246e+01   6.061 1.54e-09 ***
a6574       -7.326e+01  2.740e+01  -2.674 0.007544 ** 
a5564        3.011e+01  2.683e+01   1.122 0.261885    
a2034       -2.575e+01  1.457e+01  -1.767 0.077307 .  
pdensity     2.978e-02  2.559e-02   1.164 0.244526    
pop         -1.060e-07  7.802e-05  -0.001 0.998916    
aindian      3.017e+00  4.813e+00   0.627 0.530884    
black        2.678e+00  3.528e+00   0.759 0.447810    
latino       1.267e+01  2.558e+00   4.953 7.77e-07 ***
asian        5.138e+00  1.193e+01   0.431 0.666658    
sparent      5.331e+01  1.789e+01   2.980 0.002909 ** 
mincome     -5.091e-03  4.169e-03  -1.221 0.222125    
poverty      1.457e+01  1.046e+01   1.393 0.163679    
chci        -1.719e+01  5.323e+00  -3.230 0.001253 ** 
lcp         -3.390e+00  6.214e+00  -0.545 0.585462    
ur          -3.385e+00  1.420e+01  -0.238 0.811639    
disable      7.741e+00  1.042e+01   0.743 0.457707    
hi_pub      -1.745e+01  6.109e+00  -2.856 0.004317 ** 
demv        -2.205e+01  3.134e+00  -7.036 2.51e-12 ***
hosp         1.035e-02  1.558e-02   0.664 0.506726    
vcrime      -1.950e-01  1.493e-01  -1.306 0.191574    
commute_p    3.639e+01  1.475e+01   2.467 0.013705 *  
wfh         -6.247e+01  1.168e+01  -5.346 9.75e-08 ***
computer    -4.351e+01  6.946e+00  -6.264 4.36e-10 ***
p_nursehome  3.310e+02  5.379e+01   6.154 8.69e-10 ***
p_liquor     6.062e+02  5.465e+02   1.109 0.267399    
prematured   1.474e-01  1.770e-02   8.329  < 2e-16 ***
drinking    -2.758e+01  1.114e+01  -2.477 0.013313 *  
lowbirthw    7.843e+01  2.149e+01   3.650 0.000267 ***
---
Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1

Residual standard error: 1172 on 2660 degrees of freedom
  (454 observations deleted due to missingness)
Multiple R-squared:  0.4991,	Adjusted R-squared:  0.4935 
F-statistic: 88.35 on 30 and 2660 DF,  p-value: < 2.2e-16

Compared January 2021 to December 2022:
(1) Adj. R2 increases from 0.35 to 0.49 (Model 1) from 0.48 to 0.66 (Model 5)
(2) Age 85 factor reduces its significance (by both coefficient and t-value)
(3) Race factor reduces its significance
(4) Health factor (prematured & lowbirthw) increases its significance
(5) Other significant factors remain similar significance or increase

"
