# Locate saved Qualtrics report inputs

Reads the latest response and question-description filenames for a
period from the Qualtrics log and checks that both files exist in the
selected upload folder.

## Usage

``` r
get_qualtrics_report_files(
  logfile,
  period_start,
  historical,
  frequency,
  root_folder
)
```

## Arguments

- logfile:

  Workflow log with `OriginDate`, `Action`, and `SaveData`.

- period_start:

  Date identifying the survey week or month in the log.

- historical:

  Logical. Require both inputs for a prior period.

- frequency:

  Qualtrics subfolder, either `"Weekly"` or `"Monthly"`.

- root_folder:

  Project upload folder containing the saved exports.

## Value

A character vector named `RetrieveResponse` and `RetrieveQuestionDesc`
with the two filenames. Returns `NULL` when the report was already sent
or when a current period has no saved response entry. Missing required
log entries or files raise errors.
