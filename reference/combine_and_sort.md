# Combine lists of site data and sort by site info

Combine daily data, hourly data, and site metadata. Sort the metadata
using the site priorities in
[`sort_combined_info()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/sort_combined_info.md).
Match the daily and hourly data by `DeviceID` and return them in the
same order as the metadata.

## Usage

``` r
combine_and_sort(day_list, hour_list, info_list)
```

## Arguments

- day_list:

  A list of daily data lists (each element a named list of tibbles).

- hour_list:

  A list of hourly data lists.

- info_list:

  A list of site information tibbles to row-bind and sort.

## Value

A list with entries `Day`, `Hour`, and `Info`.
