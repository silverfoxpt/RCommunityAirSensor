# Split Clarity reference station data by datasource

Filters and separates reference station data from combined Clarity
dataset. Only includes reference stations that start with "R" and are in
the tracking file.

## Usage

``` r
split_clarity_reference_data_by_datasource(
  data,
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER")
)
```

## Arguments

- data:

  Data frame containing combined Clarity data with sensor and reference
  stations

- records_folder:

  Folder containing CAMNMonitorTracking.xlsx. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

## Value

Named list of data frames, split by reference station datasource ID. The
list is empty when no tracked reference station has rows.

## Details

- Filters for sourceId starting with "R" (reference stations)

- Cross-references with monitor tracking file for valid reference
  stations
