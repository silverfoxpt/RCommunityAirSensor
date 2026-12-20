# Generate diurnal (hourly) boxplots for a month

Produce boxplots grouped by hour-of-day (0-23) for the provided
observations. Time values in `startOfPeriod` are converted to the
project's timezone and grouped by hour. Useful for visualizing diurnal
patterns across devices or data sources.

## Usage

``` r
generate_diurnal_boxplot_data(
  data,
  columnName,
  renameName,
  newLabel,
  type = "PM25",
  timezone = "Etc/GMT+5"
)
```

## Arguments

- data:

  A data.frame or tibble containing `startOfPeriod` and the variable
  column named by `columnName`.

- columnName:

  String name of the column to plot.

- renameName:

  Y-axis label string.

- newLabel:

  Plot title string.

- type:

  Character; one of `"PM25"` or `"NO2"` used to choose annotations.

- timezone:

  Timezone for grouping by hour and displaying timestamps. Defaults to
  fixed UTC-05:00.

## Value

A `ggplot` object showing hourly boxplots for the available data.
