# Install CoAirSensor, run CoAirSensor::setup_helper(), and restart R first.
if (!requireNamespace("CoAirSensor", quietly = TRUE)) {
  stop("Install CoAirSensor using the instructions in the README.", call. = FALSE)
}

use_clarity <- nzchar(Sys.getenv("CLARITYAPI"))
use_purpleair <- nzchar(Sys.getenv("PURPLEAPI"))
project_folders <- Sys.getenv(c("UPLOAD_ROOT_FOLDER", "RECORDS_ROOT_FOLDER"))
if (!all(nzchar(project_folders)) || !(use_clarity || use_purpleair)) {
  stop("Run CoAirSensor::setup_helper() to set your project folders and API keys, then restart R.",
       call. = FALSE)
}

if (!rmarkdown::pandoc_available("2.8")) {
  stop("Install Pandoc 2.8 or later to generate the reports. See the README.", call. = FALSE)
}

today <- as.Date(Sys.time(), tz = "UTC")

# Download the previous complete month and generate an instant report per provider.
if (use_clarity) {
  CoAirSensor::save_clarity_to_csv(current_date = today)
  CoAirSensor::generate_clarity_instant_report()
}

if (use_purpleair) {
  CoAirSensor::save_purpleAir_to_csv(current_date = today)
  CoAirSensor::generate_purple_air_instant_report()
}

# The combined monthly analysis uses both providers' archives.
if (use_clarity && use_purpleair) {
  previous_month <- CoAirSensor::previous_month_bounds(today, date_only = TRUE)
  CoAirSensor::render_monthly_analysis_reports(start_date_of_month = previous_month$start)
}
