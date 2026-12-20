# Get monthly Qualtrics log

Read the monthly Qualtrics log CSV from the configured upload folder.

## Usage

``` r
get_monthly_log(root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"))
```

## Arguments

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with the monthly log contents.
