# Convert and check workflow dates

`report_date_in_timezone()` takes the calendar date of a POSIX timestamp
in the requested timezone and converts other date inputs with
[`lubridate::as_date()`](https://lubridate.tidyverse.org/reference/as_date.html).
`checked_workflow_date()` also rejects invalid and future dates.

## Usage

``` r
report_date_in_timezone(date, timezone)

checked_workflow_date(date, argument = "current_date", timezone = NULL)
```

## Arguments

- date:

  Date, date string, or POSIX timestamp. Supply one value to
  `checked_workflow_date()`.

- timezone:

  IANA timezone used to interpret POSIX timestamps and determine today's
  date. When `NULL` in `checked_workflow_date()`, use
  [`lubridate::as_date()`](https://lubridate.tidyverse.org/reference/as_date.html)
  and compare to [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- argument:

  Name of the date parameter to show in validation errors.

## Value

A Date vector. `checked_workflow_date()` returns one Date.
