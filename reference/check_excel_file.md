# Check CAMN Monitor Tracking Excel File Structure

Validates the existence of the CAMNMonitorTracking.xlsx file and
verifies that it contains the required sheets with the correct column
structures for CAMN monitor tracking.

## Usage

``` r
check_excel_file(directory, testing = FALSE, debug = FALSE)
```

## Arguments

- directory:

  Character string. Directory where the Excel file should be located.

- testing:

  Logical. If TRUE, uses the alternate row offset used in tests.

- debug:

  Logical. If TRUE, prints the first missing sheet or column mismatch
  before returning FALSE.

## Value

Logical. TRUE if the Excel file exists with correct structure, FALSE
otherwise.

## Examples

``` r
if (FALSE) { # \dontrun{
check_excel_file("C:/MyProject")
} # }
```
