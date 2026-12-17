# 07_train_forecast.R
# Trains the "live" version of the model. Bluebikes publishes trip data
# months late, so tomorrow's forecast can't use yesterday's pickups. This
# model uses only things known in advance: the station's usual rhythm,
# the calendar and the weather forecast.
# Run from the project folder: Rscript R/07_train_forecast.R
# Outputs: models/lgb_forecast.txt plus the lookup files the nightly job needs

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(lightgbm)

tz_bos <- "America/New_York"
features <- readRDS("data/processed/features.rds")

# ---- Station rhythm used during training (training months only) ----
hist_avg_train <- features |>
  filter(split == "train") |>
  group_by(station_id, dow, hour_of_day) |>
  summarise(hist_avg = mean(pickups), .groups = "drop")

station_codes <- sort(unique(features$station_id))

features <- features |>
  left_join(hist_avg_train, by = c("station_id", "dow", "hour_of_day")) |>
  mutate(
    station_code = match(station_id, station_codes) - 1L,
    across(c(is_weekend, is_holiday, is_precip, in_semester, is_holiday_period, school_break), as.integer)
  )

# Only inputs that are available the evening before
feature_cols <- c(
  "station_code", "hour_of_day", "dow", "month", "is_weekend", "is_holiday",
  "in_semester", "is_holiday_period", "school_break", "temp_f", "precip_in", "snow_in", "wind_mph", "is_precip",
  "precip_last3h", "snow_last24h", "hist_avg"
)

# ---- Split, same as before ----
valid_start <- ymd_hms("2026-08-01 00:00:00", tz = tz_bos)
train <- features |> filter(split == "train", hour < valid_start)
valid <- features |> filter(split == "train", hour >= valid_start)
test  <- features |> filter(split == "test")

# Keep what the nightly job needs, then free memory
live_hist_avg <- features |>
  group_by(station_id, dow, hour_of_day) |>
  summarise(hist_avg = mean(pickups), .groups = "drop")
active_ids <- features |>
  filter(hour >= ymd_hms("2026-11-01 00:00:00", tz = tz_bos), pickups > 0) |>
  distinct(station_id) |>
  pull(station_id)
rm(features)
invisible(gc())

to_matrix <- function(df) as.matrix(df[, feature_cols])

dtrain <- lgb.Dataset(to_matrix(train), label = train$pickups,
                      categorical_feature = "station_code")
dvalid <- lgb.Dataset.create.valid(dtrain, to_matrix(valid), label = valid$pickups)

params <- list(
  objective = "poisson", metric = "l1", learning_rate = 0.05,
  num_leaves = 127, min_data_in_leaf = 100, feature_fraction = 0.9,
  bagging_fraction = 0.8, bagging_freq = 1, verbose = -1
)

model <- lgb.train(params = params, data = dtrain, nrounds = 4000,
                   valids = list(valid = dvalid), early_stopping_rounds = 50,
                   eval_freq = 50)
message("Best number of trees: ", model$best_iter)

# ---- Evaluate on the test months ----
test$pred <- predict(model, to_matrix(test), num_iteration = model$best_iter)
test$baseline <- replace_na(test$hist_avg, 0)

mae  <- function(a, p) mean(abs(a - p))
wape <- function(a, p) sum(abs(a - p)) / sum(a)

daily <- test |>
  mutate(date = as_date(hour)) |>
  group_by(station_id, date) |>
  summarise(across(c(pickups, pred, baseline), sum), .groups = "drop")

metrics <- list(
  hourly_mae          = mae(test$pickups, test$pred),
  daily_wape          = wape(daily$pickups, daily$pred),
  baseline_daily_wape = wape(daily$pickups, daily$baseline)
)

message("\nForecast model, test months:")
message("  Hourly MAE: ", round(metrics$hourly_mae, 3))
message("  Daily error (WAPE): ", round(metrics$daily_wape * 100, 1), "%")
message("  Baseline daily error: ", round(metrics$baseline_daily_wape * 100, 1), "%")

# Check the days the old model got wrong: Thanksgiving week 2026
message("\nThanksgiving week 2026, whole system:")
daily |>
  filter(date >= as.Date("2026-11-24"), date <= as.Date("2026-11-30")) |>
  group_by(date) |>
  summarise(actual = sum(pickups), predicted = round(sum(pred)), .groups = "drop") |>
  mutate(day = format(date, "%a %b %d"), error_pct = round((predicted / actual - 1) * 100)) |>
  select(day, actual, predicted, error_pct) |>
  print()

# ---- Save everything the nightly job reads ----
dir.create("models", showWarnings = FALSE)
lgb.save(model, "models/lgb_forecast.txt")
saveRDS(station_codes, "models/station_codes.rds")
saveRDS(feature_cols,  "models/feature_cols.rds")
saveRDS(metrics,       "models/forecast_metrics.rds")
saveRDS(live_hist_avg, "data/processed/hist_avg_live.rds")

# Station names and locations for stations active in November 2026
stations <- read_csv(
  "data/raw/202611-bluebikes-tripdata.csv",
  col_select = c(start_station_id, start_station_name, start_lat, start_lng),
  col_types  = cols(.default = col_character())
) |>
  filter(!is.na(start_station_id)) |>
  group_by(station_id = start_station_id) |>
  summarise(
    name = first(start_station_name),
    lat  = median(as.numeric(start_lat), na.rm = TRUE),
    lng  = median(as.numeric(start_lng), na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(station_id %in% active_ids)

saveRDS(stations, "data/processed/stations_active.rds")
message("\nActive stations saved: ", nrow(stations))
message("Saved models/lgb_forecast.txt")
