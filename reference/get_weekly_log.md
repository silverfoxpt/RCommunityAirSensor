# Get weekly Qualtrics log

Read the weekly Qualtrics log CSV from the configured upload folder.

## Usage

``` r
get_weekly_log(root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"))
```

## Arguments

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with the weekly log contents.
