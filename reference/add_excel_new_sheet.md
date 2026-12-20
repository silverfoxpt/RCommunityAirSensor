# Add New Sheet to Existing Excel File

Adds a new worksheet to an existing Excel file with specified column
names. The columns will be placed starting from row 2, column A.

## Usage

``` r
add_excel_new_sheet(excel_file_path, sheet_name, column_names_string)
```

## Arguments

- excel_file_path:

  Character string. Full path to the existing Excel file.

- sheet_name:

  Character string. Name of the new worksheet to add.

- column_names_string:

  Character string. Comma-separated column names (e.g.,
  "Name,Age,City").

## Value

Character string. Path to the modified Excel file (invisible).
