# Display and annotate analysis plot cutoffs

Set the visible plot window and record observations above its upper
limit. Readings above the descriptive table cutoff appear in a separate
warning and detail group.

## Usage

``` r
analysis_plot_window()

analysis_out_of_range_readings(data, timezone, series_labels = NULL)

add_analysis_cutoff_warning(plot, readings, type)
```

## Arguments

- data:

  Data frame with `y_value` and optional `startOfPeriod` and
  `datasourceId` columns. Supply `variable` when using `series_labels`.

- timezone:

  IANA timezone or fixed UTC-05:00 alias for the displayed timestamps.

- series_labels:

  Optional character vector mapping variable names to display labels.

- plot:

  A ggplot object to annotate.

- readings:

  A data frame from `analysis_out_of_range_readings()` or `NULL` when
  there are no readings above the plot maximum.

- type:

  Pollutant code used to label units, either `"PM25"` or `"NO2"`.

## Value

`analysis_plot_window()` returns a list of ggplot2 layers.
`analysis_out_of_range_readings()` returns a data frame with
`timestamp`, `device`, `series`, and `value`, or `NULL` when no readings
exceed the plot maximum. `add_analysis_cutoff_warning()` returns the
plot with a warning caption and Markdown details in its
`analysis_cutoff_details` attribute when readings are supplied.

## See also

[analysis_table_cutoff](https://silverfoxpt.github.io/RCommunityAirSensor/reference/analysis_table_cutoff.md),
[`generate_descriptive_stats_table()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/generate_descriptive_stats_table.md)
