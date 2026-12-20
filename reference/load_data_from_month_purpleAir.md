# Load monthly PurpleAir CSV exports

Loads the PurpleAir monthly CSV exports for a target month. The function
reads the CSVs using the frequency and datasource ID in each filename,
and returns the data structures used by the analysis reports.

## Usage

``` r
load_data_from_month_purpleAir(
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

A named list containing `PurpleAirDay`, `PurpleAirHour`, and
`PurpleAirInfo`.

## Details

**Run:**

1.  Validates the upload root folder input.

2.  Calculates the monthly folder name from the supplied date.

3.  Reads daily and hourly PurpleAir CSV files.

4.  Adds PM2.5 columns for the report templates.

5.  Loads monitor metadata for the PurpleAir sensors.

**Data processing details:**

- Datasource IDs are parsed from the four- to six-digit sensor indexes
  in filenames.

- Files are kept only when a `time_stamp` column exists.

- The returned lists are named by the parsed datasource ID.

- Daily rows retain `pm2.5_atm` and `pm2.5_alt` and copy them to
  `pm2_5ConcMass24HourMean.raw` and `pm2_5ConcMass24HourMean.value`,
  respectively.

- Hourly rows retain the same source columns and copy them to
  `pm2_5ConcMass1HourMean.raw` and `pm2_5ConcMass1HourMean.value`,
  respectively.

- The metadata table is filtered to the loaded device IDs before
  returning.

**File structure:**


    upload_root_folder/
    +-- CSV/
        +-- PurpleAir/
            +-- PurpleAir.YYYY-MM-DD.YYYY-MM-DD/
                +-- *Daily*.csv
                +-- *Hourly*.csv

## Error handling

The function stops with a clear message if `upload_root_folder` is
missing or if the monthly PurpleAir export folder cannot be read.

## See also

[`load_data_from_month_clarity`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_clarity.md)

## Examples

``` r
if (FALSE) { # \dontrun{
load_data_from_month_purpleAir(as.Date("2025-01-01"))
} # }
```
