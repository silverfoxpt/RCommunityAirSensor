# Get personnel who responded (weekly)

Get personnel who responded (weekly)

## Usage

``` r
get_responsed_personnel_list(
  responseFileName,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- responseFileName:

  Character. Filename in `CSV/Qualtrics/Weekly/` with responses.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble of personnel (with sensor rows) who responded.
