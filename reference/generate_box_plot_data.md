# Generate a simple boxplot (deprecated)

Deprecated convenience wrapper that assembles a boxplot from multiple
data sources. Left for backward compatibility.

## Usage

``` r
generate_box_plot_data(datafiles, columnName, renameName, newLabel, dataInfo)
```

## Arguments

- datafiles:

  A named list of data frames.

- columnName:

  Column name (string) to plot.

- renameName:

  Y-axis label.

- newLabel:

  Plot title.

- dataInfo:

  Monitor information table used for labels.

## Value

A `ggplot` object.
