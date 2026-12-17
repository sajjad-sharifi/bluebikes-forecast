# 02_aggregate.R
# Turns raw trip files into station-hour pickup and dropoff counts,
# with zeros filled in for hours that had no trips.
# Run from the project folder: Rscript R/02_aggregate.R
# Output: data/processed/station_hours.rds

library(dplyr)
library(readr)
library(tidyr)
library(lubridate)
library(janitor)
library(purrr)

dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)

csv_files <- list.files("data/raw", pattern = "tripdata\\.csv$", full.names = TRUE)

# Months we actually have data for, e.g. "202510"
months_present <- sub("-bluebikes-tripdata\\.csv$", "", basename(csv_files))

# Process one month at a time so the Mac Mini never holds every trip in memory
aggregate_month <- function(path) {
  message("Processing ", basename(path))

  trips <- read_csv(path, col_types = cols(.default = col_character())) |>
    clean_names()

  # Older files use starttime/stoptime, newer ones use started_at/ended_at
  if ("starttime" %in% names(trips)) {
    trips <- rename(trips, started_at = starttime, ended_at = stoptime)
  }

  trips <- trips |>
    mutate(
      start_hour = floor_date(ymd_hms(started_at, tz = "America/New_York"), "hour"),
      end_hour   = floor_date(ymd_hms(ended_at, tz = "America/New_York"), "hour")
    )

  pickups <- trips |>
    filter(!is.na(start_station_id), !is.na(start_hour)) |>
    count(station_id = start_station_id, hour = start_hour, name = "pickups")

  dropoffs <- trips |>
    filter(!is.na(end_station_id), !is.na(end_hour)) |>
    count(station_id = end_station_id, hour = end_hour, name = "dropoffs")

  full_join(pickups, dropoffs, by = c("station_id", "hour")) |>
    mutate(across(c(pickups, dropoffs), ~ replace_na(.x, 0L)))
}

station_hours <- map_dfr(csv_files, aggregate_month) |>
  # Trips that cross a month boundary show up in two files, so sum again
  group_by(station_id, hour) |>
  summarise(pickups = sum(pickups), dropoffs = sum(dropoffs), .groups = "drop") |>
  # Fill zero hours, but only between each station's first and last activity,
  # so stations that opened or closed mid-year don't get fake zeros
  group_by(station_id) |>
  complete(
    hour = seq(min(hour), max(hour), by = "hour"),
    fill = list(pickups = 0L, dropoffs = 0L)
  ) |>
  ungroup() |>
  # Remove hours in months we don't have files for (otherwise they become
  # fake zeros) and stray trips that spill past the first or last month
  filter(format(hour, "%Y%m") %in% months_present) |>
  arrange(station_id, hour)

saveRDS(station_hours, "data/processed/station_hours.rds")

# Quick check
message("\nMonths included: ", paste(months_present, collapse = ", "))
message("Rows: ", nrow(station_hours))
message("Stations: ", n_distinct(station_hours$station_id))
message("Date range: ", min(station_hours$hour), " to ", max(station_hours$hour))
message("Share of zero-pickup hours: ",
        round(mean(station_hours$pickups == 0) * 100, 1), "%")
print(head(station_hours, 10))
