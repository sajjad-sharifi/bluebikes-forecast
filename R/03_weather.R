# 03_weather.R
# Downloads hourly weather at Logan Airport from the Open-Meteo archive.
# Run from the project folder: Rscript R/03_weather.R
# Output: data/processed/weather.rds

library(jsonlite)
library(dplyr)
library(lubridate)

# Times are requested in UTC and converted to Boston time afterwards,
# which avoids duplicate hours when the clocks fall back in November
url <- paste0(
  "https://archive-api.open-meteo.com/v1/archive",
  "?latitude=42.3656&longitude=-71.0096",
  "&start_date=2023-12-31&end_date=2026-12-01",
  "&hourly=temperature_2m,precipitation,snowfall,wind_speed_10m",
  "&temperature_unit=fahrenheit&wind_speed_unit=mph&precipitation_unit=inch",
  "&timezone=GMT"
)

resp <- fromJSON(url)
w <- resp$hourly

weather <- tibble(
  hour      = with_tz(ymd_hm(w$time, tz = "UTC"), "America/New_York"),
  temp_f    = w$temperature_2m,
  precip_in = w$precipitation,
  snow_in   = w$snowfall,
  wind_mph  = w$wind_speed_10m
) |>
  arrange(hour) |>
  mutate(
    # Rain in the 3 hours before this one (wet streets, people already deterred)
    cum_precip    = cumsum(precip_in),
    precip_last3h = lag(cum_precip, 1, default = 0) - lag(cum_precip, 4, default = 0),
    # Snow over the last 24 hours, a rough stand-in for snow on the ground
    cum_snow      = cumsum(snow_in),
    snow_last24h  = cum_snow - lag(cum_snow, 24, default = 0)
  ) |>
  select(-cum_precip, -cum_snow)

saveRDS(weather, "data/processed/weather.rds")

message("Weather rows: ", nrow(weather))
message("Range: ", min(weather$hour), " to ", max(weather$hour))
message("Missing temperature hours: ", sum(is.na(weather$temp_f)))
print(summary(select(weather, -hour)))
