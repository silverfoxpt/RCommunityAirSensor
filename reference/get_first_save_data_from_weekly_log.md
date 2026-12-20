# Get first SaveData value from weekly log

Get first SaveData value from weekly log

## Usage

``` r
get_first_save_data_from_weekly_log(logFile, originDate, neededAction)
```

## Arguments

- logFile:

  A data.frame or tibble representing the log.

- originDate:

  Value to match in `OriginDate` column.

- neededAction:

  Value to match in `Action` column.

## Value

The first `SaveData` value matching the filters, or `NULL` if none.
