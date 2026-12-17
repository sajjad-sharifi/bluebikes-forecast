# Bluebikes demand forecast

A machine learning model that predicts how many Bluebikes will be picked up at every station in Boston, Cambridge and the surrounding cities, for every hour of the next day. It runs every night on a home server, pulls the weather forecast, and publishes tomorrow's forecast as an interactive dashboard.

Built in R with LightGBM, using public Bluebikes trip records and Open-Meteo weather data.

**Live dashboard:** [sajjad-sharifi.github.io/bluebikes-forecast](https://sajjad-sharifi.github.io/bluebikes-forecast/), updated every night at 9 pm Boston time.

![Nightly forecast dashboard](figures/00_dashboard.png)

![Daily pickups, actual vs model vs baseline](figures/01_system_daily.png)

## Results

The model was tested on October and November 2026, two months it never saw during training.

| Level | Model error | Station average error |
|---|---|---|
| Per station, per hour | 65.5% | 69.8% |
| Per station, per day | **22.5%** | 33.6% |
| Per station, per week | **15.7%** | 27.1% |

Error is WAPE: total prediction error as a share of total actual pickups.

At the daily level, which is how bike share operators plan rebalancing, the model cuts error by about a third compared with using each station's usual average. Single hours stay noisy because hourly pickups at one station are largely random, so the model predicts the expected level rather than the exact count.

![Error by time scale](figures/03_error_by_time_scale.png)

## What the model learned

Most of the predictive power comes from each station's weekly rhythm: the average pickups for that station, weekday and hour, both over the long term and over the last 4 and 8 weeks. Temperature is the next most important input, followed by recent pickups and rain.

![Three busiest stations, one week](figures/02_busiest_stations_week.png)

Accuracy follows station volume. Busy stations in the core of the system are predicted within 10 to 20% per day, while quiet stations on the edges swing more, since one extra rider is a large share of a small total.

![Station accuracy map](figures/04_station_accuracy_map.png)

## Two models

Bluebikes publishes trip data with a delay of weeks to months, so a forecast made tonight cannot use yesterday's pickups. The project therefore has two models:

| Model | Uses yesterday's pickups | Hourly MAE | Daily error |
|---|---|---|---|
| Full model (`05_train.R`) | Yes | 0.714 | 22.5% |
| Forecast model (`07_train_forecast.R`) | No | 0.750 | 25.3% |
| Station average baseline | No | 0.761 | 33.6% |

The forecast model is the one that runs nightly. MAE is the average number of bikes the prediction is off by, per station per hour.

## Data

- **Trips:** [Bluebikes System Data](https://bluebikes.com/system-data), January 2024 to November 2026. November 2025 and September 2026 had not been published at the time of training. Aggregated to 13 million station-hour rows across 649 stations.
- **Weather:** [Open-Meteo](https://open-meteo.com/) historical archive and forecast API, hourly, for Logan Airport.
- **Calendar:** US federal holidays, Patriots' Day, and approximate semester dates for the main Boston and Cambridge universities.

Training used January 2024 to July 2026, with August 2026 held out to decide when to stop training, and October to November 2026 as the test set.

## Pipeline

| Script | What it does |
|---|---|
| `R/01_download.R` | Downloads monthly trip files |
| `R/02_aggregate.R` | Turns trips into pickups per station per hour, filling hours with no trips as zero |
| `R/03_weather.R` | Downloads hourly weather and builds recent rain and snow features |
| `R/04_features_baseline.R` | Builds calendar, lag and rolling average features, splits train and test, scores baselines |
| `R/05_train.R` | Trains and evaluates the full LightGBM model |
| `R/06_visualize.R` | Produces the charts in `figures/` |
| `R/07_train_forecast.R` | Trains the forecast model used for live predictions |
| `R/08_predict_tomorrow.R` | Nightly job: weather forecast, predictions, CSV and dashboard |

## Running it

Requires R 4.x and these packages:

```r
install.packages(c("dplyr", "readr", "tidyr", "lubridate", "janitor", "purrr",
                   "jsonlite", "lightgbm", "ggplot2", "scales"))
```

From the project folder, run the scripts in order:

```
Rscript R/01_download.R
Rscript R/02_aggregate.R
Rscript R/03_weather.R
Rscript R/04_features_baseline.R
Rscript R/05_train.R
Rscript R/06_visualize.R
Rscript R/07_train_forecast.R
Rscript R/08_predict_tomorrow.R
```

The full run was built on a Mac Mini with 16 GB of memory and takes roughly an hour, most of it in training. `08_predict_tomorrow.R` then writes `dashboard/index.html` and `forecasts/forecast_<date>.csv`.

To run the forecast nightly on macOS, `com.shaar.bluebikes-forecast.plist` is a launchd job that runs `nightly.sh` at 9 pm. The script runs `08_predict_tomorrow.R` and pushes the public page in `docs/` to GitHub Pages. Edit the paths in both files to match your machine before loading it.

## Limitations

- The live forecast uses forecast weather, which is less accurate than the observed weather used in testing, so live accuracy will be somewhat lower than the test results.
- Semester and spring break dates are approximate. Holiday periods (the Friday after Thanksgiving, December 24 to January 1) and school breaks are flagged, but the training data contains only one Thanksgiving (November 2025 was unpublished), so the model still overpredicts the days after Thanksgiving by around 60%.
- Events (games, concerts, the Marathon route itself) are not modeled beyond the Patriots' Day holiday flag.
- Station locations come from the trip records, and stations added after November 2026 are not yet in the forecast.

## Next steps

- Record the Bluebikes live station feed every few minutes to estimate recent pickups, so the live model can use the same features as the full model.

## Author

Sajjad Sharifi, MS Urban Informatics, Northeastern University.

Built with Claude (Anthropic) as a coding assistant. I set the goals, ran and debugged the pipeline on my own server, and reviewed every result.

Trip data is provided by Bluebikes under the Bluebikes Data License Agreement, linked from the [System Data page](https://bluebikes.com/system-data).
