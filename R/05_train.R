# 05_train.R
# Trains a LightGBM model to predict hourly pickups per station,
# then compares it with the best baseline on the test months.
# Run from the project folder: Rscript R/05_train.R
# Outputs: models/lgb_pickups.txt, data/processed/test_predictions.rds

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(lightgbm)

tz_bos <- "America/New_York"
features <- readRDS("data/processed/features.rds")

# ---- Baseline station rhythm ----
# Average pickups per station, weekday and hour, from training months only
hist_avg <- features |>
  filter(split == "train") |>
  group_by(station_id, dow, hour_of_day) |>
  summarise(hist_avg = mean(pickups), .groups = "drop")

# LightGBM needs numbers, so stations become integer codes
stations <- sort(unique(features$station_id))

features <- features |>
  left_join(hist_avg, by = c("station_id", "dow", "hour_of_day")) |>
  mutate(
    station_code = match(station_id, stations) - 1L,
    across(c(is_weekend, is_holiday, is_precip, in_semester, is_holiday_period, school_break), as.integer)
  )

# Month is back in now that every month appears in training
feature_cols <- c(
  "station_code", "hour_of_day", "dow", "month", "is_weekend", "is_holiday",
  "in_semester", "is_holiday_period", "school_break", "temp_f", "precip_in", "snow_in", "wind_mph", "is_precip",
  "precip_last3h", "snow_last24h",
  "pickups_lag_1d", "pickups_lag_7d", "roll_4w", "roll_8w", "hist_avg"
)
# Both rhythms go in: hist_avg is stable but can be dated, the rolling
# averages are current but noisy. The model learns how to weigh them.

# ---- Split ----
# August 2026 is held out from training to decide when to stop adding trees
valid_start <- ymd_hms("2026-08-01 00:00:00", tz = tz_bos)

train <- features |> filter(split == "train", hour < valid_start)
valid <- features |> filter(split == "train", hour >= valid_start)
test  <- features |> filter(split == "test")

# Free memory before building the training matrices
rm(features)
invisible(gc())

to_matrix <- function(df) as.matrix(df[, feature_cols])

dtrain <- lgb.Dataset(
  to_matrix(train),
  label = train$pickups,
  categorical_feature = "station_code"
)
dvalid <- lgb.Dataset.create.valid(dtrain, to_matrix(valid), label = valid$pickups)

message("Train rows: ", nrow(train), " | Validation rows: ", nrow(valid),
        " | Test rows: ", nrow(test))

# ---- Train ----
params <- list(
  objective        = "poisson",   # suited to counts with many zeros
  metric           = "l1",        # mean absolute error, same as the baselines
  learning_rate    = 0.05,
  num_leaves       = 127,
  min_data_in_leaf = 100,
  feature_fraction = 0.9,
  bagging_fraction = 0.8,
  bagging_freq     = 1,
  verbose          = -1
)

model <- lgb.train(
  params  = params,
  data    = dtrain,
  nrounds = 4000,
  valids  = list(valid = dvalid),
  early_stopping_rounds = 50,
  eval_freq = 50
)

message("\nBest number of trees: ", model$best_iter)

# ---- Evaluate on the test months ----
test$pred <- predict(model, to_matrix(test), num_iteration = model$best_iter)

mae <- function(actual, predicted) mean(abs(actual - predicted))

# Same rows as the baseline script (test rows with a 7-day lag)
scored <- test |> filter(!is.na(pickups_lag_7d))

results <- tibble(
  method = c("Station weekday-hour average (baseline)", "LightGBM"),
  mae = c(
    mae(scored$pickups, replace_na(scored$hist_avg, 0)),
    mae(scored$pickups, scored$pred)
  )
)

message("\nTest rows scored: ", nrow(scored))
print(results)
message("Improvement over baseline: ",
        round((1 - results$mae[2] / results$mae[1]) * 100, 1), "%")
message("LightGBM MAE on all test rows (incl. first week of Oct): ",
        round(mae(test$pickups, test$pred), 3))

# ---- What the model relies on ----
message("\nFeature importance (share of total gain):")
importance <- lgb.importance(model)
print(importance[, c("Feature", "Gain")])

# ---- Save ----
dir.create("models", showWarnings = FALSE)
lgb.save(model, "models/lgb_pickups.txt")
saveRDS(
  select(test, station_id, hour, pickups, pred, hist_avg),
  "data/processed/test_predictions.rds"
)
message("\nSaved model to models/lgb_pickups.txt")
