# Read processed weekly responses

Read processed weekly responses

## Usage

``` r
get_processed_responses_list(
  responseFileName,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- responseFileName:

  Character. CSV filename within `CSV/Qualtrics/Weekly/`.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with processed responses.
