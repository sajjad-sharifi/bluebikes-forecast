# 01_download.R
# Downloads Bluebikes monthly trip files into data/raw and unzips them.
# Run from the project folder: Rscript R/01_download.R
# Months that aren't published yet are skipped.

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
options(timeout = 600)

base_url <- "https://s3.amazonaws.com/hubway-data/"

# Try Jan 2024 through Nov 2026. Bluebikes publishes with a lag,
# so the most recent months may not exist yet.
months <- format(seq(as.Date("2024-01-01"), as.Date("2026-11-01"), by = "month"), "%Y%m")

for (m in months) {
  zip_name <- paste0(m, "-bluebikes-tripdata.zip")
  zip_path <- file.path("data/raw", zip_name)

  if (file.exists(zip_path)) {
    message("Already have ", m)
    next
  }

  ok <- tryCatch({
    download.file(paste0(base_url, zip_name), zip_path, mode = "wb", quiet = TRUE)
    TRUE
  }, error = function(e) FALSE, warning = function(w) FALSE)

  if (ok) {
    unzip(zip_path, exdir = "data/raw")
    message("Downloaded ", m)
  } else {
    if (file.exists(zip_path)) file.remove(zip_path)
    message("Not available: ", m)
  }
}

csvs <- list.files("data/raw", pattern = "tripdata\\.csv$")
message("\nCSV files ready: ", length(csvs))
print(csvs)
