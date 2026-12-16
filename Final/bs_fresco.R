################################################################### 
# Final - panel data correlation and prediction (FRESCO)
# CSCI-E-116
# Brad Spitzbart
# 12/17/2026
################################################################### 
#setwd("C:/Users/brs416/Desktop/CSCI-E-116_bigdata/Final")

library(arrow)
library(dplyr)
library(tidyr)
library(ggplot2)
library(patchwork)

# read and prepare data - skip to saved csv for grading
# ds <- arrow::open_dataset(
#   file.path(getwd(), "2023-04"),
#   format = "parquet",
#   unify_schemas = TRUE
# )
# 
# df <- collect(ds)
# # keep only one row for each jid
# df <- df |>
#   dplyr::group_by(jid) |>
#   dplyr::slice_max(order_by = time, n = 1, with_ties = FALSE) |>
#   dplyr::ungroup()
# # check exit codes
# table(factor(
#   df$exitcode,
#   levels = c("COMPLETED", "TIMEOUT", "CANCELLED", "NODE_FAIL", "FAILED")
# ))
# # might only want COMPLETED jobs, but keep all for now because queue time will be useful.
# 
# 
# # find queue and run times
# df <- df |>
#   dplyr::mutate(
#     dplyr::across(
#       c(submit_time, start_time, end_time),
#       ~ as.POSIXct(.x, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
#     ),
#     queue_time = as.numeric(difftime(start_time, submit_time, units = "secs")),
#     run_time   = as.numeric(difftime(end_time, start_time, units = "secs"))
#   )
# #exploratory
# plot(df$ncores,df$run_time)
# plot(df$ncores,df$queue_time)
# 
# # discrete values cause problems
# #ggplot(dplyr::filter(df, ncores < 10), aes(x = ncores)) +
# #  geom_histogram(binwidth = 5) +
# #  labs(x = "ncores", y = "Count", title = "ncores") +
# #  theme_minimal()
# #ggplot(dplyr::filter(df, queue_time < 500), aes(x = queue_time)) +
# #  geom_histogram(binwidth = 10) +
# #  labs(x = "queue_time (seconds)", y = "Count", title = "Queue time") +
# #  theme_minimal()
# #ggplot(dplyr::filter(df, run_time > 600), aes(x = queue_time)) +
# #  geom_histogram() +
# #  labs(x = "run_time (seconds)", y = "Count", title = "Run time") +
# #  theme_minimal()
# #ggplot(
# #  dplyr::filter(df, run_time >= 600, run_time < 10000, exitcode == "COMPLETED"),
# #  aes(x = run_time)
# #) +
# #  geom_histogram() +
# #  labs(
# #    x = "run_time (seconds)",
# #    y = "Count",
# #    title = "Completed jobs with run time under 10 minutes"
# #  ) +
# #  theme_minimal()
# 
# # yes, only use completed and run_times between 600 and 10000 sec
# df_sub <- df |>
#   dplyr::filter(
#     run_time >= 600,
#     run_time < 10000,
#     exitcode == "COMPLETED"
#   )
# # save for later
# write.csv(df_sub, "fresco_df.csv", row.names = FALSE)

# jump right to input data
df_sub <- read.csv("fresco_df.csv")
# correlations
vars <- c("queue_time", "run_time", "ncores", "timelimit", "value_memused")
corr <- cor(
  df_sub[, vars],
  use = "pairwise.complete.obs",
  method = "pearson"
)
corrplot::corrplot(
  corr,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45
)

plot_variable <- function(variable) {
  ggplot(df_sub, aes(x = time, y = .data[[variable]])) +
    geom_point(alpha = 0.4) +
    #labs(x = "Time", y = variable, title = paste(variable, "vs. time")) +
    labs(x = "Time", y = variable) +
    theme_minimal()
}

p1 <- print(plot_variable("queue_time"))
p2 <- print(plot_variable("run_time"))
p3 <- print(plot_variable("timelimit"))
p4 <- print(plot_variable("ncores"))
p5 <- print(plot_variable("value_memused"))

patchwork::wrap_plots(p1, p2, p3, p4, p5, ncol = 2, nrow = 3)

# start some fits
model_df <- df_sub |>
  dplyr::select(queue_time, timelimit, ncores, value_memused) |>
  tidyr::drop_na()

fit_linear <- lm(
  queue_time ~ timelimit + ncores + value_memused,
  data = model_df
)

fit_llinear <- lm(
  queue_time ~ timelimit + ncores + log(value_memused),
  data = model_df
)

fit_interactions <- lm(
  queue_time ~ (timelimit + ncores + value_memused)^2,
  data = model_df
)

fit_log <- lm(
  log1p(queue_time) ~ timelimit + ncores + value_memused,
  data = model_df
)

summary(fit_linear)
summary(fit_interactions)
summary(fit_log)

# try clustering
features <- c("timelimit", "ncores", "value_memused")

model_df <- df_sub |>
  dplyr::select(queue_time, dplyr::all_of(features)) |>
  tidyr::drop_na()

x <- log1p(as.matrix(model_df[, features]))
x_scaled <- scale(x)

set.seed(123)
km <- kmeans(x_scaled, centers = 4, nstart = 25)

model_df$cluster <- km$cluster

cluster_summary <- model_df |>
  dplyr::group_by(cluster) |>
  dplyr::summarise(
    n = dplyr::n(),
    mean_queue_time = mean(queue_time),
    median_queue_time = median(queue_time),
    .groups = "drop"
  )

cluster_summary

# test
predict_and_check <- function(ncores, timelimit, value_memused, k = 10) {
  features <- c("timelimit", "ncores", "value_memused")
  
  newdata <- data.frame(
    timelimit = timelimit,
    ncores = ncores,
    value_memused = value_memused
  )
  
  # Predictions from the three linear models
  estimates <- c(
    linear = as.numeric(predict(fit_linear, newdata = newdata)),
    interactions = as.numeric(predict(fit_interactions, newdata = newdata)),
    log_model = max(0, expm1(predict(fit_log, newdata = newdata)))
  )
  
  # Scale the input using the same center and scale as the clustering data
  x_new <- log1p(as.matrix(newdata[, features]))
  x_new_scaled <- scale(
    x_new,
    center = attr(x_scaled, "scaled:center"),
    scale = attr(x_scaled, "scaled:scale")
  )
  
  # Assign the input to its nearest cluster center
  center_diffs <- sweep(km$centers, 2, as.numeric(x_new_scaled), "-")
  input_cluster <- which.min(rowSums(center_diffs^2))
  
  cluster_estimate <- cluster_summary$mean_queue_time[
    match(input_cluster, cluster_summary$cluster)
  ]
  estimates <- c(estimates, clustering = cluster_estimate)
  
  # Find the k closest observed rows in the same scaled feature space
  train_diffs <- sweep(as.matrix(x_scaled), 2, as.numeric(x_new_scaled), "-")
  distances <- sqrt(rowSums(train_diffs^2))
  nearest_idx <- order(distances)[seq_len(min(k, length(distances)))]
  
  closest_rows <- model_df[nearest_idx, c(features, "queue_time"), drop = FALSE]
  closest_rows$training_row <- nearest_idx
  closest_rows$distance <- distances[nearest_idx]
  
  # Compare each estimate against the actual queue times in those nearby rows
  actual_nearby <- model_df$queue_time[nearest_idx]
  
  error_summary <- data.frame(
    model = names(estimates),
    estimate = as.numeric(estimates),
    mean_abs_error = vapply(
      estimates,
      function(p) mean(abs(actual_nearby - p), na.rm = TRUE),
      numeric(1)
    ),
    median_abs_error = vapply(
      estimates,
      function(p) median(abs(actual_nearby - p), na.rm = TRUE),
      numeric(1)
    ),
    row.names = NULL
  )
  
  list(
    input = newdata,
    predictions = data.frame(
      model = names(estimates),
      predicted_queue_time = as.numeric(estimates),
      row.names = NULL
    ),
    closest_rows = closest_rows,
    error_summary = error_summary
  )
}
result <- predict_and_check(
  ncores = 64,
  timelimit = 3600,
  value_memused = 8,
  k = 10
)

result$predictions
result$closest_rows
result$error_summary

test_grid <- expand.grid(
  ncores = c(1, 2, 48, 512),
  timelimit = c(1200, 3600, 86400),
  value_memused = c(1, 8, 100)
)

test_results <- do.call(
  rbind,
  lapply(seq_len(nrow(test_grid)), function(i) {
    inputs <- test_grid[i, ]
    
    result <- predict_and_check(
      ncores = inputs$ncores,
      timelimit = inputs$timelimit,
      value_memused = inputs$value_memused,
      k = 10
    )
    
    cbind(inputs, result$error_summary)
  })
)

test_results <- test_results[
  order(test_results$ncores,
        test_results$timelimit,
        test_results$value_memused,
        test_results$model),
]

print(test_results, row.names = FALSE)