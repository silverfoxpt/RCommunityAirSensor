# Build a matrix question body

Build a matrix question body

## Usage

``` r
create_matrix_body(
  questionStatements,
  questionText,
  questionColumns,
  allowMultipleAnswer = FALSE
)
```

## Arguments

- questionStatements:

  Character vector of row statements.

- questionText:

  Character string with the question prompt.

- questionColumns:

  Character vector of column labels.

- allowMultipleAnswer:

  Logical; if TRUE allows multiple selections per row.

## Value

A list suitable for Qualtrics question creation.
