# Find the previous calendar month's boundaries

The function locates the calendar month before the reference date in the
supplied timezone and returns its boundaries.

## Usage

``` r
previous_month_bounds(
  time,
  tz = "UTC",
  iso8601 = TRUE,
  date_only = FALSE,
  nextMonth = FALSE
)
```

## Arguments

- time:

  One Date, POSIXct timestamp, or date string used as the reference.

- tz:

  One timezone name, such as `"UTC"` (the default) or
  `"America/New_York"`. This determines the reference calendar month
  when `time` is a timestamp.

- iso8601:

  Logical. Return ISO 8601 timestamp strings when `TRUE` (the default).
  Applies when `date_only = FALSE`.

- date_only:

  Logical. Return date strings when `TRUE`. Defaults to `FALSE`.

- nextMonth:

  Logical. If `TRUE`, return the first day or instant of the reference
  month as the exclusive end. The default is the last day or second of
  the preceding month.

## Value

A list with `start` and `end` elements. With `date_only = TRUE`, each is
a `YYYY-MM-DD` string. Otherwise they are ISO 8601 timestamp strings
when `iso8601 = TRUE`, or POSIXct values when `FALSE`.

## Details

The download functions use UTC to select archive months. A report can
use a local timezone for the history window and displayed timestamps. If
the first midnight is skipped, the month begins at the first valid
instant. If it occurs twice, the month begins at the earlier instant.

## See also

[`save_clarity_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_clarity_to_csv.md),
[`save_purpleAir_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_purpleAir_to_csv.md)

## Examples

``` r
previous_month_bounds(as.Date("2026-06-01"), date_only = TRUE)
#> $start
#> [1] "2026-05-01"
#> 
#> $end
#> [1] "2026-05-31"
#> 
previous_month_bounds(as.Date("2026-06-01"), nextMonth = TRUE)
#> $start
#> [1] "2026-05-01T00:00:00Z"
#> 
#> $end
#> [1] "2026-06-01T00:00:00Z"
#> 
```
