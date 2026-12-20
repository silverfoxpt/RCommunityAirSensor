# Get analysts who responded (monthly)

Get analysts who responded (monthly)

## Usage

``` r
get_responsed_analyst_list(
  responseFileName,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- responseFileName:

  Character. Filename in `CSV/Qualtrics/Monthly/` with responses.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble of analysts who responded.
