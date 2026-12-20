# Format Timestamp to ISO 8601 Standard

Converts timestamps to standardized ISO 8601 format with proper timezone
handling. Handles both UTC (with 'Z' suffix) and other timezones (with
offset).

## Usage

``` r
format_timestamp(
  timestamp,
  tz = "UTC",
  original_format = "%Y-%m-%dT%H:%M:%SZ"
)
```

## Arguments

- timestamp:

  Timestamp vector accepted by
  [`convert_to_time()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/convert_to_time.md).

- tz:

  Character string specifying target timezone (default: "UTC")

- original_format:

  Format for character input. Defaults to ISO timestamps ending in `Z`.
  For a numeric offset in the input, use a matching format with `%z`.

## Value

Character string in ISO 8601 format

## Details

Input strings without a numeric offset are interpreted in UTC. The
target timezone is applied to the output while preserving the instant.
UTC timestamps use 'Z' suffix, other timezones use numeric offset (e.g.,
"-05:00"). Automatically inserts colon in timezone offset for proper ISO
8601 compliance.
