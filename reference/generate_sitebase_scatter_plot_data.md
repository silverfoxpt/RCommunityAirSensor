# Generate site-comparison scatterplot for a ShortCode group

Build a multi-source scatterplot comparing devices belonging to a
particular `ShortCode` (e.g. project region). The function filters
`infoData` by `shortToFilter`, binds matching `data` entries, fills
missing dates over the month, and returns a plot or `NULL` when only a
single datasource is present.

## Usage

``` r
generate_sitebase_scatter_plot_data(
  data,
  infoData,
  shortToFilter,
  columnName,
  renameName,
  newLabel,
  type = "PM25",
  start_date = NULL,
  timezone = "Etc/GMT+5"
)
```

## Arguments

- data:

  A named list of tibbles (indexed by DeviceID) or similar collection
  where each element contains a `startOfPeriod` and measurement column.

- infoData:

  A tibble/data.frame of device metadata with `DeviceID` and
  `ShortCode`.

- shortToFilter:

  ShortCode value used to select the group.

- columnName:

  String name of the measurement column.

- renameName:

  Y-axis label string.

- newLabel:

  Plot title string.

- type:

  Character; one of `"PM25"` or `"NO2"` used to choose annotations.

- start_date:

  Optional Date or coercible value indicating the month start.

- timezone:

  Timezone for plot dates and timestamps. Defaults to fixed UTC-05:00.

## Value

A `ggplot` object or `NULL` if there are not enough distinct
datasources.
