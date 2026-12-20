# Resolve a report template path

Looks for the named template in the directory set by
`REPORT_TEMPLATE_FOLDER`, then in the installed package.

## Usage

``` r
default_report_template(filename)
```

## Arguments

- filename:

  Basename of the report template.

## Value

The template path. The override folder must be an existing directory if
set. A missing bundled template raises an error when no override
applies.
