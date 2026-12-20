# Download PurpleAir history for one sensor

Downloads history data for a single PurpleAir sensor and returns a tidy
tibble.

## Usage

``` r
get_single_sensor_data_custom(
  sensor_id,
  neededFields,
  starting,
  ending,
  gap,
  api_key,
  api_base_url = "https://api.purpleair.com/v1"
)
```

## Arguments

- sensor_id:

  Character or numeric sensor identifier.

- neededFields:

  Character string of comma-separated PurpleAir field names.

- starting:

  Integer start timestamp used by the PurpleAir API.

- ending:

  Integer end timestamp used by the PurpleAir API.

- gap:

  Character or numeric averaging interval passed to the PurpleAir API.

- api_key:

  Character string containing the PurpleAir API key.

- api_base_url:

  Character string containing the PurpleAir API base URL.

## Value

A tibble of sensor history data.

## Details

Builds the PurpleAir history request for the supplied sensor and time
window, replaces missing values with `NA`, formats timestamps, and adds
a sensor index column.

## Error handling

Stops with a clear message when the API returns no history rows for the
requested sensor.
