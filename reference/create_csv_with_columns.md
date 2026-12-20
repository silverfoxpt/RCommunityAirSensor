# Create CSV File with Column Names

Creates a CSV file with specified column names from a comma-separated
string. The CSV file will have headers but no data rows.

## Usage

``` r
create_csv_with_columns(
  column_names_string,
  directory,
  filename = "template.csv"
)
```

## Arguments

- column_names_string:

  Character string. Comma-separated column names (e.g.,
  "Name,Age,City").

- directory:

  Character string. Directory where the CSV file should be created.

- filename:

  Character string. Name of the CSV file to create (default:
  "template.csv").

## Value

Character string. Path to the created CSV file (invisible).
