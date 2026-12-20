# Locate a monthly monitor workbook snapshot

Selects `CSV/QATimeshift/CAMNMonitorTracking_YYYY-MM-01.xlsx` under the
upload folder using the calendar month of the supplied date.

## Usage

``` r
monitor_snapshot_path(date, root_folder)
```

## Arguments

- date:

  Workflow date used to identify the snapshot month.

- root_folder:

  Project upload folder containing the workbook snapshots.

## Value

The workbook path. Invalid or future dates and missing snapshots raise
errors.
