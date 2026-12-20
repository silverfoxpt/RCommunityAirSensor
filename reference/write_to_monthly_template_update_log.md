# Alias for weekly template update log writer

Alias for weekly template update log writer

## Usage

``` r
write_to_monthly_template_update_log(
  originDate,
  neededAction,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- originDate:

  Value to write to `OriginDate` column.

- neededAction:

  Value to write to `Action` column.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

NULL, called for side effect.
