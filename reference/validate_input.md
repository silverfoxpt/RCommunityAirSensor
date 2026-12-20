# Read a trimmed value during interactive setup

Repeats the prompt for a required value until the user enters nonblank
text.

## Usage

``` r
validate_input(prompt, allow_empty = FALSE, variable_name = "")
```

## Arguments

- prompt:

  Text shown to the user.

- allow_empty:

  Logical. If TRUE, returns an empty string for blank input.

- variable_name:

  Character label kept for compatibility with callers.

## Value

One character string with surrounding whitespace removed.
