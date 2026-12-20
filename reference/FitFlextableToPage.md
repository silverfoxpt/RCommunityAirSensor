# Fit a flextable to a target page width

Applies `flextable` autofit and adjusts column widths to a target page
width. This is a small convenience wrapper used by report generation.

## Usage

``` r
FitFlextableToPage(ft, pgwidth = 6.5)
```

## Arguments

- ft:

  A flextable object.

- pgwidth:

  Numeric page width in inches. Default `6.5`.

## Value

A flextable object modified for page width.
