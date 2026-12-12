################################################################### 
# Final
# Brad Spitzbart
# 12/17/2026
################################################################### 
setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Final")

library(prophet)
library(ggplot2)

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

# Prophet expects a data frame with date column `ds` and numeric value `y`
prophet_data <- data.frame(
  ds = as.Date(dat$date),
  y  = as.numeric(dat$cpu_hours)
)
prophet_data <- prophet_data[complete.cases(prophet_data), ]
prophet_data <- prophet_data[order(prophet_data$ds), ]

# Fit trend plus weekly seasonality

m <- prophet(
  prophet_data,
  weekly.seasonality = TRUE,
  yearly.seasonality = TRUE,
  daily.seasonality = FALSE
)

# Forecast 365 days beyond the last date in the data
future <- make_future_dataframe(
  m,
  periods = 365,
  freq = "day",
  include_history = TRUE
)
forecast <- predict(m, future)

# Plot history, forecast, and uncertainty interval
plot(m, forecast) +
  labs(
    title = "Prophet forecast of daily CPU hours",
    x = "Date",
    y = "CPU hours"
  )

# Optional: inspect trend and weekly-seasonality components
prophet_plot_components(m, forecast)

#additional plots
last_observed_date <- max(prophet_data$ds, na.rm = TRUE)
cutoff_date <- last_observed_date - 3 * 365.25

history_plot <- subset(prophet_data, ds >= cutoff_date)
future_plot  <- subset(forecast, ds > last_observed_date)

ggplot() +
  geom_line(
    data = history_plot,
    aes(x = ds, y = y),
    color = "black"
  ) +
  geom_ribbon(
    data = future_plot,
    aes(x = ds, ymin = yhat_lower, ymax = yhat_upper),
    fill = "steelblue",
    alpha = 0.2
  ) +
  geom_line(
    data = future_plot,
    aes(x = ds, y = yhat),
    color = "blue",
    linewidth = 1
  ) +
  geom_vline(
    xintercept = as.numeric(last_observed_date),
    linetype = "dashed",
    color = "gray40"
  ) +
  labs(
    title = "CPU hours: last 3 years and 1-year Prophet forecast",
    x = "Date",
    y = "CPU hours"
  ) +
  theme_minimal()

data_2026 <- subset(
  prophet_data,
  ds >= as.Date("2026-01-01") & ds < as.Date("2027-01-01")
)

ggplot(data_2026, aes(x = ds, y = y)) +
  geom_line() +
  labs(
    title = "Daily CPU hours in 2026",
    x = "Date",
    y = "CPU hours"
  ) +
  theme_minimal()