# 09_collect_status.R
# Saves one snapshot of the Bluebikes live station feed: how many bikes,
# e-bikes and empty docks each station has right now. Run every 5 minutes
# by launchd. Over time this builds a history Bluebikes doesn't publish.
# Run from the project folder: Rscript R/09_collect_status.R
# Outputs: data/live/status/<date>.csv (one file per day, appended)
#          data/live/station_information/<date>.json (once a day)

suppressPackageStartupMessages({
  library(jsonlite)
  library(readr)
  library(lubridate)
})

tz_bos   <- "America/New_York"
base_url <- "https://gbfs.lyft.com/gbfs/1.1/bos/en/"

now_bos  <- now(tzone = tz_bos)
day      <- format(now_bos, "%Y-%m-%d")

dir.create("data/live/status", recursive = TRUE, showWarnings = FALSE)
dir.create("data/live/station_information", recursive = TRUE, showWarnings = FALSE)

# Columns kept from every snapshot, always in this order
keep <- c("station_id", "num_bikes_available", "num_ebikes_available",
          "num_bikes_disabled", "num_docks_available", "num_docks_disabled",
          "is_installed", "is_renting", "is_returning", "last_reported")

result <- tryCatch({
  feed <- fromJSON(paste0(base_url, "station_status.json"))
  st   <- as.data.frame(feed$data$stations)

  # Fill any column the feed didn't include this time, so files stay consistent
  for (col in setdiff(keep, names(st))) st[[col]] <- NA
  st <- st[, keep]

  st$fetched_at   <- format(now_bos, "%Y-%m-%d %H:%M:%S")
  st$feed_updated <- feed$last_updated

  out <- file.path("data/live/status", paste0(day, ".csv"))
  write_csv(st, out, append = file.exists(out), col_names = !file.exists(out))

  # Station names, IDs and locations change rarely: save once a day.
  # Its short_name matches the station IDs in the trip files.
  info_out <- file.path("data/live/station_information", paste0(day, ".json"))
  if (!file.exists(info_out)) {
    download.file(paste0(base_url, "station_information.json"), info_out, quiet = TRUE)
  }

  sprintf("%s ok: %d stations", format(now_bos, "%H:%M"), nrow(st))
}, error = function(e) {
  sprintf("%s FAILED: %s", format(now_bos, "%Y-%m-%d %H:%M"), conditionMessage(e))
})

message(result)
