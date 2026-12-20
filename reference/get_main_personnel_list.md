# Read main personnel list

Loads the main personnel CSV and optionally filters by role.

## Usage

``` r
get_main_personnel_list(
  role = NULL,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- role:

  Character or NULL. Role(s) to filter on. If NULL, returns all
  participants.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

A tibble of participants; filtered by `role` when provided.
