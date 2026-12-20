# Supply the timezone to a report template

Adds the timezone parameter if the template declares it in its YAML
front matter. This also supports older templates with fewer parameters.

## Usage

``` r
report_template_params(path, params, timezone)
```

## Arguments

- path:

  Path to the R Markdown template.

- params:

  Named list of parameters to pass to the template.

- timezone:

  Timezone value for the report.

## Value

The parameter list, including `timezone` when the template declares it.
