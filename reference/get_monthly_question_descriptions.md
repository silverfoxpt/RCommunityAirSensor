# Read and parse monthly question descriptions

Read and parse monthly question descriptions

## Usage

``` r
get_monthly_question_descriptions(
  questionDescFileName,
  splitLikeUnresponsed = FALSE,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- questionDescFileName:

  Character. Filename in `CSV/Qualtrics/Monthly/`.

- splitLikeUnresponsed:

  Logical. If TRUE, parse `sub` column with a different pattern.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble with separated columns depending on `splitLikeUnresponsed`.
