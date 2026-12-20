# Create the analysis report directory

Creates `CSV/Analysis-Report` under the upload root.

## Usage

``` r
create_analysis_report_directory(upload_root_folder, month = NULL)
```

## Arguments

- upload_root_folder:

  Directory containing the monthly sensor archives.

- month:

  Optional `YYYY-MM` subfolder. Omit it to create the base directory.

## Value

The absolute path to the report directory.
