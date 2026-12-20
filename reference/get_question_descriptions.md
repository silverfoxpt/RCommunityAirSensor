# Read and parse question descriptions for weekly surveys

Read and parse question descriptions for weekly surveys

## Usage

``` r
get_question_descriptions(
  questionDescFileName,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- questionDescFileName:

  Character. Filename in `CSV/Qualtrics/Weekly/`.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with separated `DeviceID`, `DeviceType`, and `Site` columns.
