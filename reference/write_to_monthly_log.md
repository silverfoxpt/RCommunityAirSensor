# Append a row to the monthly Qualtrics log

Append a row to the monthly Qualtrics log

## Usage

``` r
write_to_monthly_log(
  originDate,
  neededAction,
  saveData,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- originDate:

  Value to write to `OriginDate` column.

- neededAction:

  Value to write to `Action` column.

- saveData:

  Value to write to `SaveData` column.

- root_folder:

  Character. Root folder path. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

## Value

NULL, called for side effect.
