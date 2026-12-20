# Check if entry does not exist in log

Check if entry does not exist in log

## Usage

``` r
check_not_exist_in_log(logFile, originDate, neededAction)
```

## Arguments

- logFile:

  A data.frame or tibble representing the log.

- originDate:

  Value to match in `OriginDate` column.

- neededAction:

  Value to match in `Action` column.

## Value

Logical; `TRUE` if no matching row exists.
