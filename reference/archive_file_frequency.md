# Identify the sampling frequency of archive files

Reads the frequency from the filename in current and legacy Clarity and
PurpleAir archive formats. For other names, a single distinct `Daily` or
`Hourly` token is enough. Directory names are ignored, and matching is
case-sensitive.

## Usage

``` r
archive_file_frequency(path)
```

## Arguments

- path:

  Character vector of archive filenames or paths.

## Value

A character vector in the same order as `path`. Values are `"Daily"`,
`"Hourly"`, or `NA_character_` when the filename is missing or has no
recognizable frequency.
