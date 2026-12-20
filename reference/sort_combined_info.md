# Sort combined monitor information

Sorts a combined sites information table according to project-specific
priorities (ShortCode MNR/SYD first, Reference and Co-located grouping,
Park vs Non-park, then device type).

## Usage

``` r
sort_combined_info(data)
```

## Arguments

- data:

  A data.frame or tibble containing at least the columns `ShortCode`,
  `Subtype`, and `Type`.

## Value

The input `data` arranged according to the sorting logic.
