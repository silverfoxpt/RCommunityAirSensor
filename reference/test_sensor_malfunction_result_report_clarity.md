# Detect Sensor Malfunction Indicators in Clarity API Data

Analyzes sensor data for multiple malfunction indicators including
spikes, prolonged constant values, missing data points, duplicate
timestamps, and dominant trends. Designed for Clarity API datasets with
hourly air quality measurements.

## Usage

``` r
test_sensor_malfunction_result_report_clarity(
  data,
  timestampName,
  valueName,
  start_time,
  current_time,
  prolonged_seq_hours = 12,
  trend_domination_threshold = 0.95,
  pm25_threshold = 100,
  no2_threshold = 100,
  temperature_threshold = 60,
  humidity_threshold = 101,
  timezone = "UTC"
)
```

## Arguments

- data:

  Data frame containing sensor measurements with timestamp and value
  columns.

- timestampName:

  Character string naming the timestamp column in `data`.

- valueName:

  Character string naming the measurement column in `data`.

- start_time:

  POSIXct or character timestamp (ISO 8601 format) for expected data
  range start.

- current_time:

  POSIXct or character timestamp (ISO 8601 format) for the exclusive end
  of the expected range.

- prolonged_seq_hours:

  Numeric threshold (hours) for detecting prolonged constant sequences.
  Defaults to 12.

- trend_domination_threshold:

  Numeric threshold (0-1) for percentage of readings in a dominant
  trend. Defaults to 0.95.

- pm25_threshold:

  Numeric spike threshold for PM2.5 measurements. Defaults to 100.

- no2_threshold:

  Numeric spike threshold for NO2 measurements. Defaults to 100.

- temperature_threshold:

  Numeric spike threshold in degrees Celsius. Defaults to 60 (equivalent
  to 140 degrees Fahrenheit). Values strictly above the threshold are
  flagged.

- humidity_threshold:

  Numeric spike threshold for humidity measurements. Defaults to 101.

- timezone:

  Timezone for the returned timestamps. Defaults to UTC.

## Value

A list with elements:

- error:

  Character string indicating validation errors, or NA if none.

- spikes:

  Data frame of readings exceeding sensor thresholds.

- prolonged_sequences:

  Data frame of prolonged constant/zero value runs.

- trends_flag:

  Logical indicating if trend dominance was detected.

- trends_type:

  Character string describing dominant trend direction, or NA.

- missing_timestamps:

  Data frame of missing timestamps within the expected range.

- duplicate_timestamps:

  Data frame of duplicate consecutive timestamps.

## Details

**Run:**

1.  **Validation**: Checks that required columns exist in the data

2.  **Data transformation**: Renames columns and converts timestamps to
    POSIXct format

3.  **Spike detection**: Identifies data points exceeding
    sensor-specific thresholds

4.  **Timestamp validation**: Detects duplicate and missing timestamps

5.  **Sequence detection**: Identifies prolonged sequences of constant
    or zero values

6.  **Trend analysis**: Calculates if readings are dominated by
    increasing/decreasing trends

**Data processing details:**

- Timestamps are expected in ISO 8601 format ("%Y-%m-%dT%H:%M:%SZ")

- Sensor type (PM2.5, NO2, temperature, humidity) is auto-detected from
  `valueName`

- Missing timestamps assume expected hourly data points

- Prolonged sequences include runs of zero values, NA values, or
  repeated values. A gap longer than one hour starts a new run.

- Trend analysis examines the full dataset for dominant monotonic
  patterns

- Clarity temperature measurements and thresholds use degrees Celsius;
  values are not converted.

## Error handling

Returns `list(error = "Timestamp column missing")` or
`list(error = "Value column missing")` if required columns are not
found. Otherwise returns `error = NA`.
