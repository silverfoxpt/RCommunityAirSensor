# Generate paired boxplots

Create a double-boxplot for two variables across multiple data sources.
Reference monitors contribute only the second series.

## Usage

``` r
generate_double_box_plot(
  datafiles,
  columnName1,
  columnName2,
  renameName,
  newLabel,
  dataInfo,
  renameLegend1,
  renameLegend2,
  type = NULL,
  timezone = "Etc/GMT+5"
)
```

## Arguments

- datafiles:

  Named list of data frames.

- columnName1:

  First column name (string). Reference monitors may omit this column.

- columnName2:

  Second column name (string).

- renameName:

  Y-axis label.

- newLabel:

  Plot title.

- dataInfo:

  Monitor metadata with `DeviceID`, `ShortCode` and `Type`.

- renameLegend1:

  Legend label for first variable.

- renameLegend2:

  Legend label for second variable.

- type:

  Optional pollutant (`"PM25"` or `"NO2"`) for the warnings below the
  figure.

- timezone:

  Timezone for timestamps in the warnings. Defaults to fixed UTC-05:00.

## Value

A `ggplot` object.
