# Read the monthly Qualtrics analyst roster

Selects rows with the `Analyst` role from
`CSV/Imports/MainPersonnel.csv`. The monthly workflow supports a single
analyst.

## Usage

``` r
get_monthly_analysts(root_folder)
```

## Arguments

- root_folder:

  Project upload folder containing the roster CSV.

## Value

A tibble with zero or one analyst rows. More than one raises an error.

## See also

[`get_main_personnel_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_main_personnel_list.md)
