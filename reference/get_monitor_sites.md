# Read monitor sites from timeshift workbook

Loads the "MonitorStatus" sheet from the monthly CAMN monitor tracking
workbook and performs basic filtering to return only active public sites
with valid short codes.

## Usage

``` r
get_monitor_sites(
  date = Sys.Date(),
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- date:

  Date. Date used to determine the monthly timeshift filename. Defaults
  to [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with monitor site information.
