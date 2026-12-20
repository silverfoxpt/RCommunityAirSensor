# Split Clarity data by datasource IDs

Separates a combined Clarity dataset into individual data frames for
each specified datasource ID (sensor).

## Usage

``` r
split_clarity_data_by_datasource(data, datasourceIds)
```

## Arguments

- data:

  Data frame containing combined Clarity sensor data

- datasourceIds:

  Character vector of datasource IDs to split by

## Value

List of data frames, one per datasource ID. Empty data returns error
frame.

## Details

If no data is found for a datasource ID, returns a data frame with error
message. This helps identify missing sensors during processing.
