# Download PurpleAir data and save to CSV files

Downloads PurpleAir sensor data for the previous month, saves daily and
hourly CSV exports for each sensor, and records a log entry to avoid
duplicate runs.

## Usage

``` r
save_purpleAir_to_csv(
  current_date = as.Date(.workflow_now(), tz = "UTC"),
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
  purpleair_api_key = Sys.getenv("PURPLEAPI"),
  is_testing = FALSE,
  automatic_download = Sys.getenv("AUTOMATIC_DOWNLOAD", unset = "MANUAL")
)
```

## Arguments

- current_date:

  Date, date string, or timestamp used to select the preceding UTC
  calendar month. Defaults to today in UTC.

- root_folder:

  Character string specifying the root folder path for file operations.
  Defaults to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- records_folder:

  Character string specifying the folder path where the monitor tracking
  Excel file is located. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

- purpleair_api_key:

  Character string containing the PurpleAir API key. Defaults to
  `Sys.getenv("PURPLEAPI")`.

- is_testing:

  Logical. When `TRUE`, remove the rate-limiter delay. Requests use the
  configured provider endpoint unless intercepted by tests.

- automatic_download:

  Mode for incomplete downloads. `"AUTO_ACCEPT"` saves the available
  data and marks the month complete, `"AUTO_REJECT"` leaves the archive
  and log untouched, and `"MANUAL"` prompts for Y/N in an interactive R
  session. Non-interactive `"MANUAL"` runs follow `"AUTO_REJECT"`.
  Defaults to `AUTOMATIC_DOWNLOAD`, or `"MANUAL"` when that variable is
  unset. Values are case-sensitive and invalid values raise an error
  before downloading.

## Value

NULL (invisible). Called for side effects: creates CSV files and appends
to a log.

## Details

**Run:**

1.  **Validation**: Checks required parameters and folder structure

2.  **Log check**: Verifies if data for the target month has already
    been processed

3.  **Time calculation**: Determines the previous month's date range for
    data extraction

4.  **Retrieve monitor info**: Retrieves sensor information from monitor
    tracking

5.  **API requests**: Downloads data for each sensor using the PurpleAir
    API

6.  Uses `automatic_download` to decide whether to save an incomplete
    download

7.  **File operations**: Creates folder structure and saves CSV files
    (daily and hourly)

8.  **Logging**: Records completion status to prevent duplicate
    processing

**Data processing details:**

- Uses
  [`previous_month_bounds()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/previous_month_bounds.md)
  to compute timestamps for the previous month

- Splits and saves sensor data by device ID

**File structure:**


    root_folder/
    +-- CSV/
        +-- PurpleAir/
            +-- PurpleAir.YYYY-MM-DD.YYYY-MM-DD/
                +-- [sensor files]
    +-- CSV/Exports/PurpleAirLog.csv

## Error handling

Stops with clear messages if required inputs are missing or file
operations fail. Individual API request errors are reported while the
remaining requests continue. If any request fails, lists the failed
sensor IDs and frequencies. Accepting the incomplete download saves
successful downloads and records `COMPLETED` in `PurpleAirLog.csv`, even
if no requests succeeded. Declining leaves the archives and log
untouched so the month can be retried. Complete downloads are saved
without confirmation. Later runs skip completed months.

## See also

[`previous_month_bounds`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/previous_month_bounds.md),
[`read_monitor_info_from_monitor_tracking`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/read_monitor_info_from_monitor_tracking.md),
[`get_single_sensor_data_custom`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_single_sensor_data_custom.md),
[`save_aq_to_csv`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_aq_to_csv.md)

## Examples

``` r
if (FALSE) { # \dontrun{
save_purpleAir_to_csv(Sys.Date(), root_folder = "~/project_uploads")
} # }
```
