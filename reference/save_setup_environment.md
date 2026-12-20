# Save settings selected during interactive setup

Preserves other lines in the environment file. Ask before replacing a
different value, and apply defaults only for keys absent from both the
file and the supplied values. A change to the file detected during setup
raises an error before replacement.

## Usage

``` r
save_setup_environment(env_file, values, defaults)
```

## Arguments

- env_file:

  Path to the environment file.

- values:

  Named character vector of settings selected during setup, with values
  formatted for an R environment file.

- defaults:

  Named character vector of fallback settings.

## Value

Character vector of the keys accepted during this run.
