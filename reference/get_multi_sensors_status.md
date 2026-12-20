# Download PurpleAir status for multiple sensors

Downloads sensor status data for a set of PurpleAir sensors and returns
a tidy tibble.

## Usage

``` r
get_multi_sensors_status(
  sensor_ids,
  neededFields,
  api_key,
  api_base_url = "https://api.purpleair.com/v1"
)
```

## Arguments

- sensor_ids:

  Character or numeric sensor identifiers.

- neededFields:

  Character string of comma-separated PurpleAir field names.

- api_key:

  Character string containing the PurpleAir API key.

- api_base_url:

  Character string containing the PurpleAir API base URL.

## Value

A tibble of sensor status data.

## Details

Builds the PurpleAir sensor list request, replaces missing values with
`NA`, and returns the requested fields for the supplied sensor IDs.

## Error handling

Stops with a clear message when the API returns no status rows for the
requested sensors.
