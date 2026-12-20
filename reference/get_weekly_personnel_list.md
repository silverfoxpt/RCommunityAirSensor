# Read weekly personnel list from timeshift workbook

Loads the "SitesAndHosts" sheet from the monthly CAMN monitor tracking
workbook and returns a tibble of contact names, emails, and site short
codes. The reporting month can be overridden with the `date` argument.

## Usage

``` r
get_weekly_personnel_list(
  date = Sys.Date(),
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- date:

  Date. Date used to determine the monthly timeshift filename. Defaults
  to [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with columns `Name`, `Email`, `SiteShortCode`, `FirstName`,
`LastName`.
