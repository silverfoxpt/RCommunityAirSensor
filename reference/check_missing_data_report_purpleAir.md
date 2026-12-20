# Check Data Completeness for a Sensor Field

Counts distinct UTC hours with a nonmissing value for the specified
field.

## Usage

``` r
check_missing_data_report_purpleAir(
  sensor_index,
  field_name,
  hourly_data,
  countThisMonth,
  start_time = NULL
)
```

## Arguments

- sensor_index:

  Integer index of the sensor in the hourly data list.

- field_name:

  Character string naming the field to check.

- hourly_data:

  List of data frames containing sensor measurements.

- countThisMonth:

  Integer count of expected measurements for the month.

- start_time:

  First expected UTC hour of the archive window, as a date or timestamp.
  Supply this to exclude hours outside the window. If omitted, distinct
  UTC hours are counted across the input.

## Value

`"Full"` if all expected measurements are present, `"Null"` if the data
or a required field is absent, or `"Miss: X.XX %"` with the percentage
of missing measurements.
