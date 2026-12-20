# Copy the original QA Monitor tracking workbook for monthly QA

Copies the `CAMNMonitorTracking.xlsx` workbook from a records location
into a QA-specific upload folder and appends the current month to the
filename. This function only performs file operations and does not
attempt to install or load packages; dependencies are
namespace-qualified.

## Usage

``` r
copy_original_QAMonitorFile(
  base_file = file.path(Sys.getenv("RECORDS_ROOT_FOLDER"), "CAMNMonitorTracking.xlsx"),
  new_folder = file.path(Sys.getenv("UPLOAD_ROOT_FOLDER"), "CSV", "QATimeshift"),
  date = .workflow_today(),
  overwrite = TRUE
)
```

## Arguments

- base_file:

  Character. Full path to the source workbook. Defaults to
  file.path(Sys.getenv("RECORDS_ROOT_FOLDER"),
  "CAMNMonitorTracking.xlsx").

- new_folder:

  Character. Destination folder where the dated copy will be placed.
  Defaults to file.path(Sys.getenv("UPLOAD_ROOT_FOLDER"), "CSV",
  "QATimeshift").

- date:

  Date. Date used to compute the month suffix. Defaults to the current
  date.

- overwrite:

  Logical. Replace an existing snapshot for the month. Defaults to
  `TRUE`. Use `FALSE` to reuse an existing snapshot.

## Value

`invisible(TRUE)` after copying or reusing the snapshot.

## Details

Performs minimal validation: checks that the source file exists and
creates the destination folder if necessary.

## Error handling

Stops with informative messages when the source file does not exist or
the copy operation fails.
