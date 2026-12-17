# 04_features_baseline.R
# Joins weather and calendar info to the station-hour counts, builds lag
# features, splits train/test by time, and scores simple baselines.
# Run from the project folder: Rscript R/04_features_baseline.R
# Outputs: data/processed/features.rds, data/processed/baselines.csv

library(dplyr)
library(tidyr)
library(lubridate)
library(readr)

tz_bos <- "America/New_York"

station_hours <- readRDS("data/processed/station_hours.rds")
weather <- readRDS("data/processed/weather.rds")

# ---- Holidays ----
# Federal holidays plus Patriots' Day (Massachusetts), calculated per year.
# wday numbers: 1 = Monday ... 7 = Sunday
nth_wday <- function(year, month, wday, n) {
  first <- make_date(year, month, 1)
  first + (wday - wday(first, week_start = 1)) %% 7 + 7 * (n - 1)
}
last_wday <- function(year, month, wday) {
  last <- make_date(year, month, 1) + months(1) - days(1)
  last - (wday(last, week_start = 1) - wday) %% 7
}
# Fixed-date holidays plus the weekday they're observed on when they fall on a weekend
observed <- function(d) {
  wd <- wday(d, week_start = 1)
  c(d, d[wd == 6] - 1, d[wd == 7] + 1)
}
holidays_for <- function(y) {
  c(
    observed(make_date(y, c(1, 6, 7, 11, 12), c(1, 19, 4, 11, 25))),
    nth_wday(y, 1, 1, 3),   # MLK Day
    nth_wday(y, 2, 1, 3),   # Presidents' Day
    nth_wday(y, 4, 1, 3),   # Patriots' Day (Marathon)
    last_wday(y, 5, 1),     # Memorial Day
    nth_wday(y, 9, 1, 1),   # Labor Day
    nth_wday(y, 10, 1, 2),  # Columbus / Indigenous Peoples' Day
    nth_wday(y, 11, 4, 4)   # Thanksgiving
  )
}
holidays <- do.call(c, lapply(2024:2026, holidays_for))

# ---- University semesters ----
# Approximate class periods for the big Boston and Cambridge universities.
# Refine these from Northeastern, MIT, Harvard and BU calendars if you want.
semesters <- tibble(
  start = as.Date(c("2024-01-22", "2024-09-03", "2025-01-21",
                    "2025-09-02", "2026-01-20", "2026-09-02")),
  end   = as.Date(c("2024-05-10", "2024-12-13", "2025-05-09",
                    "2025-12-12", "2026-05-08", "2026-12-11"))
)
semester_days <- do.call(c, Map(function(s, e) seq(s, e, by = "day"),
                                semesters$start, semesters$end))

# ---- Holiday periods and school breaks ----
# Days around holidays when offices close and people travel, beyond the
# official holiday itself: the Friday after Thanksgiving and Dec 24 to Jan 1
thanksgivings <- do.call(c, lapply(2024:2026, function(y) nth_wday(y, 11, 4, 4)))
holiday_period_days <- c(
  thanksgivings + 1,
  do.call(c, lapply(2023:2026, function(y) seq(make_date(y, 12, 24), make_date(y + 1, 1, 1), by = "day")))
)
# Weeks when many students leave town: Thanksgiving (Wednesday to Sunday)
# and an approximate spring break window covering most Boston universities
spring_breaks <- tibble(
  start = as.Date(c("2024-03-09", "2025-03-08", "2026-03-07")),
  end   = as.Date(c("2024-03-24", "2025-03-23", "2026-03-22"))
)
school_break_days <- c(
  do.call(c, lapply(thanksgivings, function(d) seq(d - 1, d + 3, by = "day"))),
  do.call(c, Map(function(s, e) seq(s, e, by = "day"), spring_breaks$start, spring_breaks$end))
)

# ---- Lag features ----
# Pickups at the same station and same clock hour 1 day and 7 days earlier.
# Built with joins on time, not row offsets, so missing months give NA
# instead of silently using the wrong hour.
lag_1d <- station_hours |>
  transmute(station_id, hour = hour + days(1), pickups_lag_1d = pickups) |>
  filter(!is.na(hour)) |>
  distinct(station_id, hour, .keep_all = TRUE)

lag_7d <- station_hours |>
  transmute(station_id, hour = hour + days(7), pickups_lag_7d = pickups) |>
  filter(!is.na(hour)) |>
  distinct(station_id, hour, .keep_all = TRUE)

# ---- Build the feature table ----
split_date <- ymd_hms("2026-10-01 00:00:00", tz = tz_bos)

features <- station_hours |>
  left_join(weather, by = "hour") |>
  left_join(lag_1d, by = c("station_id", "hour")) |>
  left_join(lag_7d, by = c("station_id", "hour")) |>
  mutate(
    hour_of_day = lubridate::hour(hour),
    dow         = wday(hour, week_start = 1),   # 1 = Monday, 7 = Sunday
    month       = month(hour),
    date        = as_date(hour),
    is_weekend  = dow >= 6,
    is_holiday  = date %in% holidays,
    is_precip   = precip_in > 0,
    in_semester = date %in% semester_days,
    is_holiday_period = date %in% holiday_period_days,
    school_break      = date %in% school_break_days,
    split       = if_else(hour < split_date, "train", "test")
  )

# ---- Recent station rhythm ----
# Average pickups at the same station, weekday and hour over the previous
# 4 and 8 weeks. Uses only the past, so it follows ridership trends instead
# of averaging over years, and never peeks at the hour being predicted.
features <- features |>
  arrange(station_id, dow, hour_of_day, hour) |>
  group_by(station_id, dow, hour_of_day) |>
  mutate(
    cs      = cumsum(pickups),
    n_prev  = row_number() - 1L,
    prev_cs = lag(cs, 1, default = 0L),
    roll_4w = (prev_cs - lag(cs, 5, default = 0L)) / pmin(n_prev, 4),
    roll_8w = (prev_cs - lag(cs, 9, default = 0L)) / pmin(n_prev, 8)
  ) |>
  ungroup() |>
  mutate(across(c(roll_4w, roll_8w), ~ if_else(is.finite(.x), .x, NA_real_))) |>
  select(-cs, -n_prev, -prev_cs) |>
  arrange(station_id, hour)

saveRDS(features, "data/processed/features.rds")

message("Feature rows: ", nrow(features))
message("Train rows: ", sum(features$split == "train"),
        " | Test rows: ", sum(features$split == "test"))
message("Rows missing weather: ", sum(is.na(features$temp_f)))
message("Rows missing 7-day lag: ", sum(is.na(features$pickups_lag_7d)))

# ---- Baselines ----
# Average pickups for each station, weekday and hour, learned from training only
hist_avg <- features |>
  filter(split == "train") |>
  group_by(station_id, dow, hour_of_day) |>
  summarise(hist_avg = mean(pickups), .groups = "drop")

# Score every baseline on the same test rows (those with a 7-day lag)
test <- features |>
  filter(split == "test", !is.na(pickups_lag_7d)) |>
  left_join(hist_avg, by = c("station_id", "dow", "hour_of_day")) |>
  mutate(hist_avg = replace_na(hist_avg, 0))

mae <- function(actual, predicted) mean(abs(actual - predicted))

baselines <- tibble(
  method = c("Always predict zero",
             "Same hour last week",
             "Station weekday-hour average (all training years)",
             "Station weekday-hour average (last 8 weeks)"),
  mae = c(mae(test$pickups, 0),
          mae(test$pickups, test$pickups_lag_7d),
          mae(test$pickups, test$hist_avg),
          mae(test$pickups, replace_na(test$roll_8w, 0)))
)

write_csv(baselines, "data/processed/baselines.csv")

message("\nTest rows scored: ", nrow(test))
message("Mean pickups per station-hour in test: ", round(mean(test$pickups), 3))
print(baselines)
