# Check Data Completeness Over Date Range

Validates that all expected timestamps within a date range are present
in the data. Useful for checking data collection coverage across
specific date intervals.

## Usage

``` r
test_full_timestamp_range_report_purpleAir(
  data,
  timestampName,
  startDay,
  endDay,
  gap,
  returnDiff = FALSE
)
```

## Arguments

- data:

  Data frame containing timestamp column.

- timestampName:

  Character string naming the timestamp column in `data`.

- startDay:

  Character string for start date in "YYYY-MM-DD" format.

- endDay:

  Character string for end date in "YYYY-MM-DD" format.

- gap:

  Character string specifying time interval (e.g., "1 day", "1 hour").

- returnDiff:

  Logical. If TRUE, returns count of missing timestamps. If FALSE,
  returns logical indicating completeness. Defaults to FALSE.

## Value

If `returnDiff = FALSE`, returns logical indicating whether all expected
timestamps are present. If `returnDiff = TRUE`, returns numeric count of
missing timestamps.
