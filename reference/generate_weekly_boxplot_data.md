# Generate weekly (day-of-week) boxplots for a month

Create boxplots grouped by day-of-week (Mon..Sun) covering the specified
month. If `start_date` is not provided the function will attempt to read
the month start from `params$myData$Date` in the Rmd rendering
environment.

## Usage

``` r
generate_weekly_boxplot_data(
  data,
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

- start_date:

  Optional Date or coercible value indicating the month start.

- timezone:

  Timezone for grouping by weekday and displaying timestamps. Defaults
  to fixed UTC-05:00.

## Value

A `ggplot` object showing day-of-week boxplots for the month.
