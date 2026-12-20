# Download from Clarity API, process, and save to CSV files

This function downloads air quality data from the Clarity API for the
previous month, processes it into organized datasets, and saves both
sensor and reference station data to CSV files. It includes duplicate
detection to prevent re-processing of data.

## Usage

``` r
save_clarity_to_csv(
  current_date = as.Date(.workflow_now(), tz = "UTC"),
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
  clarity_api_key = Sys.getenv("CLARITYAPI"),
  aggregation_periods = c("day", "hour"),
  automatic_download = Sys.getenv("AUTOMATIC_DOWNLOAD", unset = "MANUAL")
)
```

## Arguments

- current_date:

  Date, date string, or timestamp used to select the preceding UTC
  calendar month. Defaults to today in UTC.

- root_folder:

  Character string specifying the root folder path for all file
  operations. Defaults to the UPLOAD_ROOT_FOLDER environment variable.
  Must be a valid directory path.

- records_folder:

  Character string specifying the folder path where
  CAMNMonitorTracking.xlsx is located. Defaults to the
  RECORDS_ROOT_FOLDER environment variable. Must be a valid directory
  path

- clarity_api_key:

  Character string containing the Clarity API key for authentication.
  Defaults to the CLARITYAPI environment variable. Required for API
  access.

- aggregation_periods:

  Character vector specifying time aggregation periods for data
  download. Defaults to c("day", "hour"). Must contain one or both of:
  "day" (24-hour averages) and "hour" (hourly data). Cannot be empty,
  contain duplicates, or have more than 2 periods. Each period generates
  separate API requests and output files.

- automatic_download:

  Mode for incomplete downloads. `"AUTO_ACCEPT"` saves the available
  data and marks the month complete, `"AUTO_REJECT"` leaves the archive
  and log untouched, and `"MANUAL"` prompts for Y/N in an interactive R
  session. Non-interactive `"MANUAL"` runs follow `"AUTO_REJECT"`.
  Defaults to `AUTOMATIC_DOWNLOAD`, or `"MANUAL"` when that variable is
  unset. Values are case-sensitive and invalid values raise an error
  before downloading.

## Value

NULL.

## Details

**Run:**

1.  **Validation**: Checks required parameters and environment variables

2.  **Log check**: Verifies if data for the target month has already
    been processed

3.  **Time calculation**: Determines the previous month's date range for
    data extraction

4.  **Retrieve monitor info**: Retrieves sensor information from
    CAMNMonitorTracking.xlsx

5.  **API requests**: Downloads data from Clarity API for each
    organization ID

6.  Uses `automatic_download` to decide whether to save an incomplete
    download

7.  **Data processing**: Splits and formats data by sensor and reference
    stations

8.  **File operations**: Creates folder structure and saves CSV files

9.  **Logging**: Records completion status to prevent duplicate
    processing

**Data processing details:**

- Retrieves unique organization IDs from monitor tracking data

- Downloads data for each aggregation period (daily and hourly by
  default)

- Warns about returned datasource IDs absent from the tracking workbook
  and skips their rows

- Formats timestamps using
  [`format_timestamp()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/format_timestamp.md)

- Separates sensor data from reference station data

- Splits data by individual sensor/datasource IDs

- Removes duplicated reference stations by name

**File structure:**


    root_folder/
    +-- CSV/
    |   +-- Clarity/
    |   |   +-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
    |   |       +-- [sensor files with Daily/Hourly data]
    |   +-- Clarity-Reference/
    |       +-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
    |           +-- [reference station files with Daily/Hourly data]
    +-- CSV/Exports/ClarityLog.csv (processing log)

## Error handling

The function will stop execution with error messages if:

- `root_folder` is NULL, empty, or the environment variable is not set

- `clarity_api_key` is NULL, empty, or the environment variable is not
  set

- `aggregation_periods` is NULL, empty, contains invalid values,
  duplicates, or more than 2 periods

- `automatic_download` has an invalid value

- An existing log file cannot be read

- Monitor tracking file is inaccessible or contains no eligible Clarity
  organizations

- Directory creation fails due to permissions

Requests that fail or return invalid reports are reported while the
remaining requests continue. If any request fails, the function lists
the affected organizations and frequencies. Accepting the incomplete
download saves available sensor and reference data and records
`COMPLETED` in `ClarityLog.csv`, even if no requests succeeded.
Declining leaves the archives and log untouched so the month can be
retried. Complete downloads are saved without confirmation. Later runs
skip completed months.

## See also

[`previous_month_bounds`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/previous_month_bounds.md)
for date range calculations,
[`read_monitor_info_from_monitor_tracking`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/read_monitor_info_from_monitor_tracking.md)
for sensor metadata,
[`clarity_get_organization_data`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/clarity_get_organization_data.md)
for API data retrieval

## Examples

``` r
if (FALSE) { # \dontrun{
# Basic usage with current system date
save_clarity_to_csv(Sys.Date())

# Process data for a specific month
save_clarity_to_csv(as.Date("2025-07-15"))

# Custom configuration for different environment - daily data only
save_clarity_to_csv(
  current_date = Sys.Date(),
  root_folder = "/path/to/data/storage",
  clarity_api_key = "your_api_key_here",
  aggregation_periods = c("day")  # Only daily data
)

# Download only hourly data
save_clarity_to_csv(
  current_date = Sys.Date(),
  aggregation_periods = c("hour")  # Only hourly data
)

# Download both daily and hourly (default behavior)
save_clarity_to_csv(
  current_date = Sys.Date(),
  aggregation_periods = c("day", "hour")  # Both periods
)
} # }
```
