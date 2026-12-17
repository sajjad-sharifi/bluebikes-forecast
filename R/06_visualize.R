# 06_visualize.R
# Charts showing how the model performs on the test months (Oct and Nov 2026).
# Run from the project folder: Rscript R/06_visualize.R
# Output: four PNG charts in figures/

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(ggplot2)
library(scales)

dir.create("figures", showWarnings = FALSE)

# ---- Load predictions ----
preds <- readRDS("data/processed/test_predictions.rds") |>
  mutate(
    baseline = replace_na(hist_avg, 0),
    date     = as_date(hour)
  )

# Station names and locations, taken from the most recent trip file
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
  )

# ---- Shared style ----
col_actual <- "#1f2933"
col_model  <- "#d9480f"
col_base   <- "#9aa5b1"
caption_txt <- "Data: Bluebikes trip history, Open-Meteo. Model: LightGBM trained Jan 2024 to Aug 2026."

theme_set(
  theme_minimal(base_size = 12) +
    theme(
      plot.title         = element_text(face = "bold", size = 15),
      plot.title.position = "plot",
      plot.caption       = element_text(colour = "grey45", size = 8),
      panel.grid.minor   = element_blank(),
      legend.position    = "top",
      legend.justification = "left"
    )
)

wape <- function(actual, predicted) sum(abs(actual - predicted)) / sum(actual)

# ---- Chart 1: the whole system, day by day ----
daily_system <- preds |>
  group_by(date) |>
  summarise(Actual = sum(pickups), Model = sum(pred), Baseline = sum(baseline),
            .groups = "drop") |>
  pivot_longer(-date, names_to = "series", values_to = "pickups") |>
  mutate(series = factor(series, levels = c("Actual", "Model", "Baseline")))

p1 <- ggplot(daily_system, aes(date, pickups, colour = series, linewidth = series)) +
  geom_line() +
  scale_colour_manual(values = c(Actual = col_actual, Model = col_model, Baseline = col_base)) +
  scale_linewidth_manual(values = c(Actual = 0.9, Model = 0.9, Baseline = 0.6)) +
  scale_y_continuous(labels = comma) +
  scale_x_date(date_breaks = "1 week", date_labels = "%b %d") +
  labs(
    title    = "Daily Bluebikes pickups, October and November 2026",
    subtitle = "The model follows weather-driven dips that the station averages miss",
    x = NULL, y = "Pickups per day", colour = NULL, linewidth = NULL,
    caption  = caption_txt
  )
ggsave("figures/01_system_daily.png", p1, width = 10, height = 5.5, dpi = 300, bg = "white")

# ---- Chart 2: one week at the three busiest stations ----
top3 <- preds |>
  group_by(station_id) |>
  summarise(total = sum(pickups), .groups = "drop") |>
  slice_max(total, n = 3) |>
  left_join(stations, by = "station_id") |>
  mutate(name = coalesce(name, station_id))

week <- preds |>
  filter(station_id %in% top3$station_id,
         date >= as.Date("2026-10-19"), date <= as.Date("2026-10-25")) |>
  left_join(select(top3, station_id, name), by = "station_id") |>
  mutate(name = factor(name, levels = top3$name))

p2 <- ggplot(week, aes(hour)) +
  geom_col(aes(y = pickups), fill = "grey80", width = 3000) +
  geom_line(aes(y = pred), colour = col_model, linewidth = 0.7) +
  facet_wrap(~ name, ncol = 1, scales = "free_y") +
  scale_x_datetime(date_breaks = "1 day", date_labels = "%a %b %d") +
  labs(
    title    = "Hour by hour at the three busiest stations",
    subtitle = "Grey bars: actual pickups. Orange line: model prediction. Week of Oct 19, 2026",
    x = NULL, y = "Pickups per hour",
    caption  = caption_txt
  ) +
  theme(strip.text = element_text(face = "bold", hjust = 0))
ggsave("figures/02_busiest_stations_week.png", p2, width = 10, height = 8, dpi = 300, bg = "white")

# ---- Chart 3: error shrinks as you zoom out in time ----
scales_tbl <- bind_rows(
  preds |> mutate(level = "Station-hour") |>
    select(level, pickups, pred, baseline),
  preds |> group_by(station_id, date) |>
    summarise(across(c(pickups, pred, baseline), sum), .groups = "drop") |>
    mutate(level = "Station-day") |> select(level, pickups, pred, baseline),
  preds |> group_by(station_id, week = floor_date(date, "week", week_start = 1)) |>
    summarise(across(c(pickups, pred, baseline), sum), .groups = "drop") |>
    mutate(level = "Station-week") |> select(level, pickups, pred, baseline)
) |>
  group_by(level) |>
  summarise(Model = wape(pickups, pred), Baseline = wape(pickups, baseline),
            .groups = "drop") |>
  mutate(level = factor(level, levels = c("Station-hour", "Station-day", "Station-week")))

message("\nError as a share of actual pickups (WAPE):")
print(scales_tbl)

p3 <- scales_tbl |>
  pivot_longer(-level, names_to = "series", values_to = "wape") |>
  mutate(series = factor(series, levels = c("Model", "Baseline"))) |>
  ggplot(aes(level, wape, fill = series)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  geom_text(aes(label = percent(wape, accuracy = 1)),
            position = position_dodge(width = 0.75), vjust = -0.4, size = 3.5) +
  scale_fill_manual(values = c(Model = col_model, Baseline = col_base)) +
  scale_y_continuous(labels = percent, expand = expansion(mult = c(0, 0.1))) +
  labs(
    title    = "Hourly counts are noisy, daily and weekly totals are predictable",
    subtitle = "Total prediction error as a share of actual pickups, test months",
    x = NULL, y = "Error (WAPE)", fill = NULL,
    caption  = caption_txt
  )
ggsave("figures/03_error_by_time_scale.png", p3, width = 9, height = 5.5, dpi = 300, bg = "white")

# ---- Chart 4: map of where the model is most and least accurate ----
station_acc <- preds |>
  group_by(station_id, date) |>
  summarise(pickups = sum(pickups), pred = sum(pred), .groups = "drop") |>
  group_by(station_id) |>
  summarise(total = sum(pickups), daily_wape = wape(pickups, pred), .groups = "drop") |>
  filter(total >= 100) |>             # skip very quiet stations, where % error is unstable
  inner_join(stations, by = "station_id") |>
  filter(!is.na(lat), !is.na(lng),
         between(lat, 42.15, 42.55), between(lng, -71.35, -70.85)) |>  # Boston area only
  arrange(desc(total))

message("\nStations on the map: ", nrow(station_acc))
message("Latitude range: ", paste(round(range(station_acc$lat), 3), collapse = " to "))
message("Longitude range: ", paste(round(range(station_acc$lng), 3), collapse = " to "))

p4 <- ggplot(station_acc, aes(lng, lat)) +
  geom_point(aes(size = total, colour = daily_wape), alpha = 0.85) +
  scale_colour_viridis_c(option = "plasma", labels = percent,
                         limits = c(0, 0.6), oob = squish, direction = -1) +
  scale_size_area(max_size = 6, labels = comma) +
  coord_quickmap() +
  labs(
    title    = "Where the model is most and least accurate",
    subtitle = "Daily prediction error per station, Oct and Nov 2026. Larger dots = more pickups",
    colour = "Daily error", size = "Pickups",
    caption  = caption_txt
  ) +
  theme(
    axis.title      = element_blank(),
    axis.text       = element_blank(),
    panel.grid      = element_blank(),
    legend.position = "right"
  )
ggsave("figures/04_station_accuracy_map.png", p4, width = 8, height = 9, dpi = 300, bg = "white")

message("\nSaved 4 charts to figures/")
