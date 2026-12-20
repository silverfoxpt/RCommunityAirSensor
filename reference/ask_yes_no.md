# Read a yes or no answer during interactive setup

Accepts `y`, `yes`, `n`, or `no`, ignoring case and surrounding
whitespace. Other answers prompt again.

## Usage

``` r
ask_yes_no(prompt)
```

## Arguments

- prompt:

  Text shown before the yes or no prompt.

## Value

`TRUE` for yes or `FALSE` for no.
