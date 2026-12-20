# Check for Required Data Frame Columns

Verifies that all required columns are present in a data frame.
Optionally prints debug messages about missing headers.

## Usage

``` r
test_full_headers_report_clarity(data, headers, debug = F)
```

## Arguments

- data:

  Data frame to check.

- headers:

  Character vector of required column names.

- debug:

  Logical. If TRUE, prints messages about missing headers. Defaults to
  FALSE.

## Value

Logical. TRUE if all headers are present, FALSE otherwise.
