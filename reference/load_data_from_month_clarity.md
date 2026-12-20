# Load monthly Clarity CSV exports

Loads the Clarity and Clarity reference monthly CSV exports for a target
month. The function reads the daily and hourly files, keys them by
datasource ID, and returns the data structures used by the analysis
reports.

## Usage

``` r
load_data_from_month_clarity(
  start_date_of_month = Sys.time(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
  timezone = "Etc/GMT+5"
)
```

## Arguments

- start_date_of_month:

  Date or date-like value used to select the target month. Defaults to
  today in `timezone`.

- upload_root_folder:

  Character string specifying the root upload folder. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- records_folder:

  Folder containing CAMNMonitorTracking.xlsx. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

- timezone:

  IANA timezone used to select the month. Defaults to UTC-05:00.

## Value

A named list containing `Day`, `Hour`, `DayReference`, `HourReference`,
`Info`, `ReferenceInfo`, and `Date`.

## Details

**Run:**

1.  Validates the upload root folder input.

2.  Calculates the monthly folder name from the supplied date.

3.  Reads daily and hourly Clarity CSV files.

4.  Reads daily and hourly Clarity reference CSV files.

5.  Loads monitor metadata for the Clarity sensors and reference sites.

**Data processing details:**

- Daily and hourly files are identified by their filenames in the
  monthly CSV export folders.

- Files are kept only when they include a `datasourceId` column.

- The returned lists are named by the first `datasourceId` value in each
  file.

- Reference data are loaded from the `Clarity-Reference` export folder.

**File structure:**


    upload_root_folder/
    +-- CSV/
        +-- Clarity/
        |   +-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
        |       +-- *Daily*.csv
        |       +-- *Hourly*.csv
        +-- Clarity-Reference/
            +-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
                +-- *Daily*.csv
                +-- *Hourly*.csv

## Error handling

The function stops with a clear message if `upload_root_folder` is
missing or if the monthly Clarity export folders cannot be read.

## See also

[`load_data_from_month_purpleAir`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_purpleAir.md)

## Examples

``` r
if (FALSE) { # \dontrun{
load_data_from_month_clarity(as.Date("2025-01-01"))
} # }
```
