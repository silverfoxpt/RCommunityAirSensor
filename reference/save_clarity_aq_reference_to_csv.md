# Save Clarity reference station data to CSV file

Exports Clarity reference station data to a standardized CSV file
format. Uses 2-digit year format and extracts datasource ID from the
data.

## Usage

``` r
save_clarity_aq_reference_to_csv(tb, average, foldername, current_date)
```

## Arguments

- tb:

  Data frame containing reference station data with datasourceId column

- average:

  Character string specifying aggregation period ("Daily", "Hourly")

- foldername:

  Character string path to output directory

- current_date:

  Date object used to determine file naming dates

## Value

NULL (function called for side effects)

## Details

File naming convention: YYMMDD-YYMMDD_datasourceId_average.csv Where
datasourceId is extracted from the first row of the data.

## Error handling

Empty reference data or a row without a `datasourceId` raises an error
before any CSV is written.
