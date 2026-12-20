# Concentrate monthly Qualtrics responses into structured lists

Collects and merges monthly Qualtrics question descriptions, responses,
personnel and monitor information into a single named list for
downstream reporting. It reads saved inputs from the upload folder.

## Usage

``` r
qualtrics_concentrate_monthly_data_from_responses(
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  current_date = Sys.Date()
)
```

## Arguments

- upload_root_folder:

  Character. Root folder for uploads/exports. Defaults to the
  environment variable `UPLOAD_ROOT_FOLDER` if set.

- current_date:

  Date used to select the reporting month. Defaults to today.

## Value

A named list with elements: `PersonnelInfo`, `Responsed`, `Unresponsed`,
`QuestionDesc`, `RawResponses`, `Monitors`, `QuestionOtherInfo`,
`UnresolvedMonitor`, `UnresolvedNotes`, and `UnresolvedUpdates`
(explicit follow-up decisions keyed by issue), or `NULL` when the
current month has no saved response or the report was already sent.

## Details

Uses the latest response and question-description filenames in the
monthly log and the workbook snapshot for the selected month. The
analyst roster and unresolved-monitor list come from the current import
CSVs.
