# Check hourly archive coverage for one measurement

Counts distinct whole UTC hours with a nonmissing measurement. With a
start time, coverage is restricted to the expected hourly interval.

## Usage

``` r
check_archive_field_completeness(
  readings,
  field,
  timestamp_field,
  expected_count,
  start_time
)
```

## Arguments

- readings:

  Data frame with archive timestamps and measurements.

- field:

  Name of the measurement column to check.

- timestamp_field:

  Name of the timestamp column. Values are parsed with
  [`report_time()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/normalize_report_timezone.md).

- expected_count:

  Positive integer number of expected hours.

- start_time:

  First expected whole UTC hour, included in the interval. Supply `NULL`
  to count valid hours anywhere in the supplied data.

## Value

One string, either `"Null"` for an absent column, `"Full"` for complete
coverage, or missing coverage in the form `"Miss: 25.00 %"`.
