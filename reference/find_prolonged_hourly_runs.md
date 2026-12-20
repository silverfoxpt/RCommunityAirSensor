# Find prolonged runs of repeated hourly values

Splits runs when the value changes or the gap between readings exceeds
one hour. Missing measurements are represented by `-9999`.

## Usage

``` r
find_prolonged_hourly_runs(values, timestamps, threshold_hours)
```

## Arguments

- values:

  Numeric measurements in chronological order.

- timestamps:

  Corresponding POSIX timestamps or epoch seconds, ordered from earliest
  to latest.

- threshold_hours:

  Minimum elapsed run duration in hours. Runs must strictly exceed this
  value.

## Value

A tibble with the value, length, start and end indices, start and end
timestamps, and elapsed hours for each qualifying run.
