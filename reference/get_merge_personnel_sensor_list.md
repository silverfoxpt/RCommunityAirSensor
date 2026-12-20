# Merge personnel list with sensor/site information

Joins weekly personnel (hosts) with monitor site information so
personnel are associated with sensors at their site. Optional
`sensorType` filters the returned rows.

## Usage

``` r
get_merge_personnel_sensor_list(
  sensorType = NULL,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  date = .workflow_today()
)
```

## Arguments

- sensorType:

  Character or NULL. Optional pattern to filter the `Type` column.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- date:

  Date. Date used to determine the monthly timeshift filename. Defaults
  to [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

## Value

A tibble with merged personnel and site/sensor information.
