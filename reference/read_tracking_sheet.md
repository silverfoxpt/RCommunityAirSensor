# Read a worksheet from a monitor tracking workbook

Uses row 2 as the header, starts at column A, and reads through the last
populated row. Blank and duplicate header names are repaired.

## Usage

``` r
read_tracking_sheet(path, sheet, last_column)
```

## Arguments

- path:

  Path to the tracking XLSX file.

- sheet:

  Worksheet name or index.

- last_column:

  One-based index of the last column to read.

## Value

A tibble containing the selected worksheet range.
