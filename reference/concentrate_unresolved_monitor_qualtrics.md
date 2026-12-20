# Consolidate unresolved monitors from survey data

Examines `myData$Monitors` for indicators (asterisks) that signal
unresolved issues and appends new occurrences to `unresolvedList` with a
reason code. An occurrence is identified by its month, device ID, and
reason.

## Usage

``` r
concentrate_unresolved_monitor_qualtrics(
  myData,
  unresolvedList,
  current_date = Sys.Date()
)
```

## Arguments

- myData:

  A list-like object with a `Monitors` data.frame/tibble.

- unresolvedList:

  A tibble to which new unresolved rows will be appended.

- current_date:

  Date used to assign the issue's origin month. Defaults to today.

## Value

The updated `unresolvedList` tibble.
