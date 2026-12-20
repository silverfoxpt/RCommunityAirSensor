# Setup CAMN Monitor Tracking Excel File

Creates an Excel workbook with predefined sheets for CAMN monitor
tracking when the target file is missing. An existing workbook is kept
as-is.

## Usage

``` r
setup_excel_file(directory)
```

## Arguments

- directory:

  Character string. Directory where the Excel file should be created.

## Value

Character string. Path to the tracking workbook (invisible).

## Examples

``` r
if (FALSE) { # \dontrun{
setup_excel_file("C:/MyProject")
} # }
```
