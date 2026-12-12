################################################################################ 
# HW8b
# Structural Change
# Brad Spitzbart
# CSCI-E-116 11/11/2026
# Created from H08b_strucchange.R and GPT-6 Luna
# By William Yu, UCLA Anderson Forecast
# updated 10/19/2022
# Reference: https://cran.r-project.org/web/packages/strucchange/strucchange.pdf
# https://cran.r-project.org/web/packages/strucchange/vignettes/strucchange-intro.pdf
################################################################################
library(dplyr)
library(zoo)
library(strucchange)
library(fredr)

# PAYEMS is monthly. Start in Dec. 1947 to calculate Jan. 1948's change.
payems <- fredr(
  series_id = "PAYEMS",
  observation_start = as.Date("1947-12-01"),
  observation_end   = as.Date("2019-12-01")
) %>%
  arrange(date) %>%
  mutate(
    monthly_job_growth = log(value) - lag(log(value)),
    quarter = as.yearqtr(date)
  ) %>%
  filter(date >= as.Date("1948-01-01")) %>%
  group_by(quarter) %>%
  summarise(
    job_growth = mean(monthly_job_growth, na.rm = TRUE),
    .groups = "drop"
  )

# GDPC1 is quarterly. Start in 1947 Q4 to calculate 1948 Q1's change.
gdp <- fredr(
  series_id = "GDPC1",
  observation_start = as.Date("1947-10-01"),
  observation_end   = as.Date("2019-10-01")
) %>%
  arrange(date) %>%
  mutate(
    gdp_growth = log(value) - lag(log(value)),
    quarter = as.yearqtr(date)
  )
#  select(quarter, gdp_growth)

# Combine, create the lag, and retain the requested balanced sample.
dat <- inner_join(payems, gdp, by = "quarter") %>%
  arrange(quarter) %>%
  filter(
    quarter >= as.yearqtr("1948 Q1", format = "%Y Q%q"),
    quarter <= as.yearqtr("2019 Q4", format = "%Y Q%q")
  ) %>%
  mutate(job_growth_lag = lag(job_growth)) %>%
  filter(complete.cases(job_growth, job_growth_lag, gdp_growth))

# Check: 1948 Q1 through 2019 Q4 should give 288 quarterly observations.
#stopifnot(nrow(dat) == 288)
stopifnot(!anyNA(dat))

# 1. Full-sample regression
fit0 <- lm(job_growth ~ job_growth_lag + gdp_growth, data = dat)
summary(fit0)

# Stability test: null hypothesis is stable regression coefficients.
# A small p-value is evidence against stability.
stability_test <- sctest(
  job_growth ~ job_growth_lag + gdp_growth,
  data = dat,
  type = "supF",
  h = 0.15
)
stability_test

# Optional fluctuation-process plot, following the supplied script.
efp_fit <- efp(
  job_growth ~ job_growth_lag + gdp_growth,
  data = dat,
  type = "RE"
)
plot(efp_fit)

# 2. Estimate exactly three break dates
bp3 <- breakpoints(
  job_growth ~ job_growth_lag + gdp_growth,
  data = dat,
  breaks = 3,
  h = 0.10
)

summary(bp3)

# Print the estimated break dates
breakdates(bp3, breaks = 3)

# 3. Re-estimate with segment-specific intercepts and slopes
dat$segment <- breakfactor(
  bp3,
  breaks = 3,
  labels = c("S1", "S2", "S3", "S4")
)

fit3 <- lm(
  job_growth ~ 0 + segment/(job_growth_lag + gdp_growth),
  data = dat
)
summary(fit3)

#plot
# Breakpoints are observation indices; each is the last observation
# in a segment.
bp_idx <- bp3$breakpoints
q <- as.numeric(dat$quarter)

# Put each vertical line halfway between the break quarter
# and the following quarter.
bp_x <- q[bp_idx] + 0.125

plot(
  q, dat$job_growth,
  type = "l",
  xlab = "Year",
  ylab = "Job Growth",
  main = "Job Growth with Estimated Structural Breaks"
)

lines(q, fitted(fit3), col = "blue", lwd = 2)
abline(v = bp_x, col = "red", lty = 2, lwd = 2)

# Label the x-axis in five-year increments
ticks <- seq(ceiling(min(q) / 5) * 5, max(q), by = 5)
axis(1, at = ticks, labels = format(zoo::as.yearqtr(ticks), "%Y"))

legend(
  "topleft",
  legend = c("Observed Job Growth", "Segmented-model fitted values", "Breaks"),
  col = c("black", "blue", "red"),
  lty = c(1, 1, 2),
  lwd = c(1, 2, 2),
  bty = "n"
)

# Show the estimated break quarters (last quarter of each segment)
data.frame(
  break_index = bp_idx,
  break_quarter = as.character(dat$quarter[bp_idx])
)