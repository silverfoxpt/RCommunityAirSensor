# Annotation values for scatterplots

Return plotting annotation values (labels and numeric thresholds) for
common pollutants used in plots.

## Usage

``` r
GetAnnotateInfoForScatterplot(type)
```

## Arguments

- type:

  Character: one of "PM25" or "NO2".

## Value

A named list with `hourlyLabel`, `annualLabel`, `hourlyValue`, and
`annualValue`. For PM2.5, the `hourlyLabel` and `hourlyValue` slots give
the 24-hour reference, and `referenceNote` provides its plot caption.
