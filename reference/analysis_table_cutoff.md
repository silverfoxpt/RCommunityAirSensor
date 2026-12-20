# Monthly analysis display and summary cutoffs

Descriptive tables include readings at or below `analysis_table_cutoff`
(500). Plots use a visible y-axis range from 0 to `analysis_plot_max`
(60) and annotate readings above that range. The plot window is applied
after the plotted statistics are calculated.

## Usage

``` r
analysis_table_cutoff

analysis_plot_max
```

## Format

Numeric scalars expressed in the units of the plotted or summarized
measurement.

An object of class `numeric` of length 1.
