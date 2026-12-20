# Read unresolved monitor list

Read unresolved monitor list

## Usage

``` r
get_unresolved_monitor_log(root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"))
```

## Arguments

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with unresolved monitors (all columns read as character).
