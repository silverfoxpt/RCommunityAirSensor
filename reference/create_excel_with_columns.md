# Create Excel File with Column Names

Creates an Excel file with specified column names from a comma-separated
string. The Excel file will have headers in row 1 starting from column
A, but no data rows. Requires the 'openxlsx' package to be installed.

## Usage

``` r
create_excel_with_columns(
  column_names_string,
  directory,
  filename = "template.xlsx",
  sheet_name = "Sheet1"
)
```

## Arguments

- column_names_string:

  Character string. Comma-separated column names (e.g.,
  "Name,Age,City").

- directory:

  Character string. Directory where the Excel file should be created.

- filename:

  Character string. Name of the Excel file to create (default:
  "template.xlsx").

- sheet_name:

  Character string. Name of the worksheet (default: "Sheet1").

## Value

Character string. Path to the created Excel file (invisible).
