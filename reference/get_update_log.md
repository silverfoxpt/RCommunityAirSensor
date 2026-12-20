# Get Qualtrics template update log

Read the Qualtrics update log CSV from the configured upload folder.

## Usage

``` r
get_update_log(root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"))
```

## Arguments

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with the update log contents.
