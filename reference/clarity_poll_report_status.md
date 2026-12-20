# Poll Clarity API for report completion

Polls the Clarity API report endpoint until the report is ready or
timeout. Checks at most 50 times, with 10 seconds between checks.

## Usage

``` r
clarity_poll_report_status(reportId, clarityKey)
```

## Arguments

- reportId:

  Character string of the report ID to check

- clarityKey:

  Character string containing the Clarity API key

## Value

List containing the status and download URLs of a successful report.
Failed reports, invalid responses and poll exhaustion raise an error.
