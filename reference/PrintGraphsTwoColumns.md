# Print a list of ggplot objects two-per-row

Helper that prints a list of ggplot/patched plots two per row using
[`patchwork::plot_layout`](https://patchwork.data-imaginist.com/reference/plot_layout.html).
Accepts NULL placeholders in the list.

## Usage

``` r
PrintGraphsTwoColumns(myGraph, show_cutoff_details = FALSE)
```

## Arguments

- myGraph:

  A list of ggplot/patchwork objects, or one ggplot to print at full
  width.

- show_cutoff_details:

  Print readings above the analytical plot maximum beneath the graphs as
  Markdown.

## Value

NULL (called for side effects - prints plots).
