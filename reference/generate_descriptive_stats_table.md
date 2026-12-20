# Generate descriptive statistics table

Produce a `flextable` summary table for a list of data sources using
readings at or below 500.

## Usage

``` r
generate_descriptive_stats_table(
  datafiles,
  columnName,
  renameName,
  monitorInfo,
  title = "Sample Title - Please fill"
)
```

## Arguments

- datafiles:

  Named list of data frames.

- columnName:

  Column name (string) to summarize.

- renameName:

  Title/label for the statistic column.

- monitorInfo:

  Monitor metadata table with `DeviceID`, `ShortCode`, and `Type`.

- title:

  Optional title used in table header (not currently shown).

## Value

A `flextable` object.
