# Validate, convert, and format report timestamps

Reports use IANA timezones. The aliases `"UTC-5"`, `"UTC-05"`, and
`"UTC-05:00"` select fixed UTC-05:00 (`"Etc/GMT+5"`) year-round. Use
`"America/New_York"` for Eastern time with daylight saving.

## Usage

``` r
normalize_report_timezone(timezone)

report_timezone_label(timezone)

report_time(timestamp, timezone)

format_report_time(timestamp, timezone)
```

## Arguments

- timezone:

  One timezone name. Pass the value from `normalize_report_timezone()`
  to `report_time()` or `report_timezone_label()`.

- timestamp:

  A vector of POSIX timestamps, dates, Unix epoch seconds, or timestamp
  strings with or without a numeric offset. Strings without an offset
  are interpreted in UTC.

## Value

`normalize_report_timezone()` returns a validated timezone name and
errors for unsupported input. `report_timezone_label()` returns its
display label. `report_time()` returns a POSIXct vector in the requested
timezone. `format_report_time()` returns ISO 8601 strings with their
offset or a trailing `Z` for UTC.
