# Generate combined scatterplot for a month

Create a time-series scatterplot of calibrated values and optional raw
values across a one-month range. The function will normalize the
`startOfPeriod` column, expand the x-axis to include the entire month
(based on `start_date`), and annotate with pollutant standards based on
`type`.

## Usage

``` r
generate_scatter_plot_data(
  data,
  columnName1,
  columnName2,
  renameName,
  newLabel,
  type = "PM25",
  start_date = NULL,
  timezone = "Etc/GMT+5"
)
```

## Arguments

- data:

  A data.frame or tibble containing a `startOfPeriod` column and the
  measured variables named by `columnName2` and, when supplied,
  `columnName1`.

- columnName1:

  String name of the raw column, or `NULL` for a calibrated-only plot.

- columnName2:

  String name of the second column (e.g. calibrated values).

- renameName:

  Y-axis label string.

- newLabel:

  Plot title string.

- type:

  Character; one of `"PM25"` or `"NO2"` used to choose annotations.

- start_date:

  Optional Date or coercible value indicating the month start (defaults
  to `params$myData$Date` when available).

- timezone:

  Timezone for plot dates and timestamps. Defaults to fixed UTC-05:00.

## Value

A `ggplot` object showing daily points for the month.
