# Validate identifying fields in a Clarity download

Checks that the export has at least one row and a nonblank
`datasourceId` for every row. Measurement quality is checked separately
by reporting workflows.

## Usage

``` r
validate_clarity_data(data, description)
```

## Arguments

- data:

  Data frame containing the Clarity export.

- description:

  Label identifying the export in error messages.

## Value

Invisibly returns `NULL` on success. Invalid exports raise an error.
