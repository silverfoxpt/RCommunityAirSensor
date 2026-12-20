# Calculate Total Hours in Previous Month

Counts hourly UTC timestamps within the previous calendar month in the
selected timezone. Useful for validating hourly sensor data.

## Usage

``` r
get_last_month_hours(date_str, tz = "UTC")
```

## Arguments

- date_str:

  Character string or Date object representing the reference date

- tz:

  Timezone used for the calendar month. Defaults to UTC.

## Value

Numeric value representing total hours in previous month
