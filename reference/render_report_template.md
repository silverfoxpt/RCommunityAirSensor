# Render a CoAirSensor report template

Stages bundled templates in a temporary directory before knitting. R
Markdown renders custom templates from their supplied paths.

## Usage

``` r
render_report_template(
  template_path,
  params,
  output_file = NULL,
  envir = parent.frame()
)
```

## Arguments

- template_path:

  Path to the R Markdown input file.

- params:

  Named list of template parameters.

- output_file:

  Output filename or path. With `NULL`, use the template's default
  filename. Bundled templates write to the working directory in that
  case.

- envir:

  Environment in which to evaluate the report chunks.

## Value

The rendered output path from
[`rmarkdown::render()`](https://pkgs.rstudio.com/rmarkdown/reference/render.html).
