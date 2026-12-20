# Download the CSV for a completed Clarity report

Polls a historical report, passes its first download URL to the supplied
fetch callback, and validates the returned data. Warns if the report
contains additional URLs.

## Usage

``` r
clarity_download_report_csv(reportId, clarityKey, fetch_csv_func)
```

## Arguments

- reportId:

  Nonempty Clarity historical report ID.

- clarityKey:

  Clarity API key used for polling.

- fetch_csv_func:

  Function taking the download URL and report ID, in that order, and
  returning a data frame.

## Value

A nonempty data frame with a usable `datasourceId` on every row.
Polling, download, and validation failures raise errors.
