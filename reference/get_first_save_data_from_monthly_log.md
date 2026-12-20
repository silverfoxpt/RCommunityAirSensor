# Alias for monthly log lookup

Wrapper around `get_first_save_data_from_weekly_log` for monthly logs.

## Usage

``` r
get_first_save_data_from_monthly_log(logFile, originDate, neededAction)
```

## Arguments

- logFile:

  A data.frame or tibble representing the log.

- originDate:

  Value to match in `OriginDate` column.

- neededAction:

  Value to match in `Action` column.

## Value

The matched `SaveData` value or `NULL`.
