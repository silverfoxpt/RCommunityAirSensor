# Load PurpleAir Data from Archive

Loads previously saved PurpleAir sensor data from CSV archive files.
Processes both daily and hourly data for the specified month.

## Usage

``` r
load_purple_air_data_from_archive(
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

Loads daily and hourly CSVs with a four- to six-digit sensor index in
the filename and a `time_stamp` column. The filename also determines the
frequency. The returned lists are named by sensor index.
