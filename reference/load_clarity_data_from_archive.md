# Load Clarity Data from Archive

Loads previously saved Clarity sensor data from CSV archive files.
Processes both daily and hourly data for the specified month.

## Usage

``` r
load_clarity_data_from_archive(
  startDateOfMonth = Sys.Date(),
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- startDateOfMonth:

  Date used to select the target month. Defaults to today.

- root_folder:

  Character. Root of the CSV archives, defaulting to
  `UPLOAD_ROOT_FOLDER`.

## Value

List containing Daily and Hourly data frames with corresponding file
labels

## Details

Searches for CSV files in the Clarity archive folder and loads data that
contains valid `datasourceId` columns. The filename determines the
frequency. Header-only files with a recognized Clarity sensor filename
retain their headers under the ID in the filename. File labels include
archives without usable readings.
