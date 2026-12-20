# Read processed monthly responses

Read processed monthly responses

## Usage

``` r
get_monthly_responses_list(
  responseFileName,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- responseFileName:

  Character. CSV filename within `CSV/Qualtrics/Monthly/`.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with processed monthly responses.

## Details

Raises an error if `RecipientEmail` identifies more than one analyst.
