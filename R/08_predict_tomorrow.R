# 08_predict_tomorrow.R
# Predicts pickups for every active station and hour of tomorrow, using the
# Open-Meteo weather forecast, then writes a CSV and the dashboard.
# Run from the project folder: Rscript R/08_predict_tomorrow.R
# Optional: Rscript R/08_predict_tomorrow.R 2026-12-20   (forecast a specific date)
# Outputs: forecasts/forecast_<date>.csv, dashboard/index.html

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(lubridate)
  library(jsonlite)
  library(lightgbm)
})

tz_bos <- "America/New_York"

args <- commandArgs(trailingOnly = TRUE)
target_date <- if (length(args) > 0) as.Date(args[1]) else today(tzone = tz_bos) + days(1)
message("Forecasting ", target_date)

# ---- Load model and lookups ----
model         <- lgb.load("models/lgb_forecast.txt")
station_codes <- readRDS("models/station_codes.rds")
feature_cols  <- readRDS("models/feature_cols.rds")
metrics       <- readRDS("models/forecast_metrics.rds")
hist_avg      <- readRDS("data/processed/hist_avg_live.rds")
stations      <- readRDS("data/processed/stations_active.rds")

# ---- Weather forecast ----
# One day back plus three ahead, so rain and snow totals for the early
# hours of tomorrow include what fell the evening before
url <- paste0(
  "https://api.open-meteo.com/v1/forecast",
  "?latitude=42.3656&longitude=-71.0096",
  "&hourly=temperature_2m,precipitation,snowfall,wind_speed_10m",
  "&temperature_unit=fahrenheit&wind_speed_unit=mph&precipitation_unit=inch",
  "&timezone=GMT&past_days=1&forecast_days=3"
)
w <- fromJSON(url)$hourly

weather <- tibble(
  hour      = with_tz(ymd_hm(w$time, tz = "UTC"), tz_bos),
  temp_f    = w$temperature_2m,
  precip_in = w$precipitation,
  snow_in   = w$snowfall,
  wind_mph  = w$wind_speed_10m
) |>
  arrange(hour) |>
  mutate(
    across(c(precip_in, snow_in), ~ replace_na(.x, 0)),
    cum_precip    = cumsum(precip_in),
    precip_last3h = lag(cum_precip, 1, default = 0) - lag(cum_precip, 4, default = 0),
    cum_snow      = cumsum(snow_in),
    snow_last24h  = cum_snow - lag(cum_snow, 24, default = 0)
  ) |>
  select(-cum_precip, -cum_snow)

# ---- Calendar ----
nth_wday <- function(year, month, wday, n) {
  first <- make_date(year, month, 1)
  first + (wday - wday(first, week_start = 1)) %% 7 + 7 * (n - 1)
}
last_wday <- function(year, month, wday) {
  last <- make_date(year, month, 1) + months(1) - days(1)
  last - (wday(last, week_start = 1) - wday) %% 7
}
observed <- function(d) {
  wd <- wday(d, week_start = 1)
  c(d, d[wd == 6] - 1, d[wd == 7] + 1)
}
holidays_for <- function(y) {
  c(observed(make_date(y, c(1, 6, 7, 11, 12), c(1, 19, 4, 11, 25))),
    nth_wday(y, 1, 1, 3), nth_wday(y, 2, 1, 3), nth_wday(y, 4, 1, 3),
    last_wday(y, 5, 1), nth_wday(y, 9, 1, 1), nth_wday(y, 10, 1, 2),
    nth_wday(y, 11, 4, 4))
}
yr <- year(target_date)
holidays <- do.call(c, lapply((yr - 1):(yr + 1), holidays_for))

# Approximate semesters; add new ones here each year
semesters <- tibble(
  start = as.Date(c("2026-01-20", "2026-09-02", "2027-01-19", "2027-09-01")),
  end   = as.Date(c("2026-05-08", "2026-12-11", "2027-05-07", "2027-12-10"))
)
semester_days <- do.call(c, Map(function(s, e) seq(s, e, by = "day"),
                                semesters$start, semesters$end))

# Holiday periods and school breaks, same definitions as in training
thanksgivings <- do.call(c, lapply((yr - 1):(yr + 1), function(y) nth_wday(y, 11, 4, 4)))
holiday_period_days <- c(
  thanksgivings + 1,
  do.call(c, lapply((yr - 1):(yr + 1), function(y) seq(make_date(y, 12, 24), make_date(y + 1, 1, 1), by = "day")))
)
# Approximate spring breaks; add new ones here each year
spring_breaks <- tibble(
  start = as.Date(c("2026-03-07", "2027-03-06")),
  end   = as.Date(c("2026-03-22", "2027-03-21"))
)
school_break_days <- c(
  do.call(c, lapply(thanksgivings, function(d) seq(d - 1, d + 3, by = "day"))),
  do.call(c, Map(function(s, e) seq(s, e, by = "day"), spring_breaks$start, spring_breaks$end))
)

# ---- Build tomorrow's station-hour grid ----
day_start <- ymd_hms(paste(target_date, "00:00:00"), tz = tz_bos)
day_end   <- ymd_hms(paste(target_date + 1, "00:00:00"), tz = tz_bos)
hours     <- seq(day_start, day_end - 1, by = "hour")

grid <- expand_grid(station_id = stations$station_id, hour = hours) |>
  left_join(weather, by = "hour") |>
  mutate(
    hour_of_day  = lubridate::hour(hour),
    dow          = wday(hour, week_start = 1),
    month        = month(hour),
    is_weekend   = as.integer(dow >= 6),
    is_holiday   = as.integer(as_date(hour) %in% holidays),
    in_semester  = as.integer(as_date(hour) %in% semester_days),
    is_holiday_period = as.integer(as_date(hour) %in% holiday_period_days),
    school_break      = as.integer(as_date(hour) %in% school_break_days),
    is_precip    = as.integer(precip_in > 0),
    station_code = match(station_id, station_codes) - 1L
  ) |>
  left_join(hist_avg, by = c("station_id", "dow", "hour_of_day"))

if (any(is.na(grid$temp_f))) stop("Weather forecast is missing hours for ", target_date)

grid$pred <- predict(model, as.matrix(grid[, feature_cols]))

# ---- Save the CSV ----
dir.create("forecasts", showWarnings = FALSE)
grid |>
  left_join(select(stations, station_id, name), by = "station_id") |>
  transmute(station_id, name, hour = format(hour, "%Y-%m-%d %H:%M"),
            predicted_pickups = round(pred, 2)) |>
  write_csv(file.path("forecasts", paste0("forecast_", target_date, ".csv")))

# ---- Dashboard data ----
grid <- arrange(grid, station_id, hour)

station_summary <- grid |>
  group_by(station_id) |>
  summarise(
    daily  = round(sum(pred), 1),
    peak   = hour_of_day[which.max(pred)],
    hourly = list(round(pred, 2)),
    .groups = "drop"
  ) |>
  left_join(stations, by = "station_id") |>
  filter(!is.na(lat), !is.na(lng)) |>
  transmute(id = station_id, name, lat = round(lat, 5), lng = round(lng, 5),
            daily, peak, hourly) |>
  arrange(desc(daily))

system_hourly <- grid |>
  group_by(hour) |>
  summarise(hour_of_day = first(hour_of_day), value = round(sum(pred)), .groups = "drop")

tomorrow_wx <- weather |> filter(hour >= day_start, hour < day_end)

dash <- list(
  date      = format(target_date),
  generated = format(now(tzone = tz_bos), "%B %d, %Y at %H:%M"),
  total     = round(sum(grid$pred)),
  weather   = list(
    high   = round(max(tomorrow_wx$temp_f)),
    low    = round(min(tomorrow_wx$temp_f)),
    precip = round(sum(tomorrow_wx$precip_in), 2),
    snow   = round(sum(tomorrow_wx$snow_in), 1)
  ),
  system    = list(hours = system_hourly$hour_of_day, values = system_hourly$value),
  stations  = station_summary,
  accuracy  = list(daily = round(metrics$daily_wape * 100),
                   baseline = round(metrics$baseline_daily_wape * 100))
)

json <- toJSON(dash, auto_unbox = TRUE, digits = NA, na = "null")

# ---- Build the pages ----
template <- paste(readLines("dashboard/template.html", warn = FALSE), collapse = "\n")

# CARTO basemap keys live in config/, which is never committed to Git.
#   carto_key.txt         private key for the local dashboard (no website restriction)
#   carto_key_public.txt  key restricted to the GitHub Pages address, for the public page
# Without a key, the page falls back to Esri's gray canvas basemap.
read_key <- function(path) {
  if (file.exists(path)) trimws(readLines(path, n = 1, warn = FALSE)) else ""
}
make_page <- function(key) {
  page  <- gsub("__CARTO_KEY__", key, template, fixed = TRUE)
  parts <- strsplit(page, "__DASHBOARD_DATA__", fixed = TRUE)[[1]]
  paste0(parts[1], json, parts[2])
}

local_html <- make_page(read_key("config/carto_key.txt"))
writeLines(local_html, "dashboard/index.html")
writeLines(local_html, file.path("forecasts", paste0("dashboard_", target_date, ".html")))

# Public copy for GitHub Pages
dir.create("docs", showWarnings = FALSE)
writeLines(make_page(read_key("config/carto_key_public.txt")), "docs/index.html")
if (!file.exists("docs/.nojekyll")) invisible(file.create("docs/.nojekyll"))

message("Stations: ", nrow(station_summary),
        " | Expected pickups: ", format(dash$total, big.mark = ","),
        " | High ", dash$weather$high, "F, precip ", dash$weather$precip, " in")
message("Saved forecasts/forecast_", target_date, ".csv, dashboard/index.html and docs/index.html")
