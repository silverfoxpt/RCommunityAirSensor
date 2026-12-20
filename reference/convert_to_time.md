# Convert Timestamp String to POSIXct Object

Parses timestamp strings as UTC instants and returns them in the
requested output timezone. Input strings without a numeric offset are
interpreted in UTC.

## Usage

``` r
convert_to_time(
  timestamp,
  tz = "UTC",
  original_format = "%Y-%m-%dT%H:%M:%SZ"
)
```

## Arguments

- timestamp:

  Timestamp strings, POSIX timestamps, dates, or numeric seconds since
  the Unix epoch.

- tz:

  Character string specifying output timezone (default: "UTC")

- original_format:

  Format for character input. Defaults to ISO timestamps ending in `Z`.
  For a numeric offset in the input, use a matching format with `%z`.

## Value

POSIXct object in specified timezone
