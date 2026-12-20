# Get personnel who did not respond (weekly)

Get personnel who did not respond (weekly)

## Usage

``` r
get_unresponsed_personnel_list(
  responseFileName,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  date = Sys.Date()
)
```

## Arguments

- responseFileName:

  Character. Filename in `CSV/Qualtrics/Weekly/` with responses.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- date:

  Date used to select the monthly host workbook. Defaults to today.

## Value

A tibble of personnel (with sensor rows) who did not respond.
