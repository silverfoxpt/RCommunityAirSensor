# Identify and read PurpleAir archive files

These helpers recognize four- to six-digit PurpleAir sensor IDs. Numeric
integer IDs are written as digits. For archive filenames, the ID is read
from the standard PurpleAir filename or extracted from the legacy
filename.

## Usage

``` r
normalize_purpleair_sensor_ids(ids)

purpleair_id_from_filename(path)

purpleair_archive_files(folder)

read_purpleair_archive_data(files)
```

## Arguments

- ids:

  Vector of sensor IDs, typically character or numeric.

- path:

  One or more archive filenames or paths.

- folder:

  Directory to scan for `.csv` files.

- files:

  Table with `Filename` and `DeviceID` as returned by
  `purpleair_archive_files()`.

## Value

`normalize_purpleair_sensor_ids()` and `purpleair_id_from_filename()`
return character vectors with `NA` for invalid IDs.
`purpleair_archive_files()` returns a tibble of paths and valid IDs.
`read_purpleair_archive_data()` returns a list named by sensor ID. CSVs
with `time_stamp` are read into tibbles with `startOfPeriod` and
`datasourceId` added. CSVs without that column are skipped.

## See also

[`load_purple_air_data_from_archive()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_purple_air_data_from_archive.md)
