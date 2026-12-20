# Create Weekly Qualtrics Survey from Template

Creates a new Qualtrics survey from a stored QSF template for the
current week.

## Usage

``` r
qualtrics_create_weekly_survey(
  current_date = Sys.Date(),
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  template_id = Sys.getenv("QUALTRICS_WEEKLY_TEMPLATE_ID"),
  directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
  library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
  message_id = Sys.getenv("QUALTRICS_MESSAGE_ID"),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- current_date:

  Date used to determine the start of the week. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html). Future dates are
  rejected before making requests or writing files.

- qualtrics_api_key:

  Character API key for Qualtrics. Defaults to
  Sys.getenv("QUALTRICS_API_KEY").

- template_id:

  Character ID of the QSF template. Defaults to
  Sys.getenv("QUALTRICS_WEEKLY_TEMPLATE_ID").

- directory_id:

  Character directory id for Qualtrics library. Defaults to
  Sys.getenv("QUALTRICS_DIRECTORY_ID").

- library_id:

  Character library id for Qualtrics. Defaults to
  Sys.getenv("QUALTRICS_LIBRARY_ID").

- message_id:

  Character message id used for mailing (optional). Defaults to
  Sys.getenv("QUALTRICS_MESSAGE_ID").

- upload_root_folder:

  Root folder for the weekly log. Defaults to `UPLOAD_ROOT_FOLDER`.

## Value

Invisibly returns the new survey_id (character) if created, or NULL if
no action was taken.

## Details

**Run:**

1.  Validate required parameters and API key

2.  Determine the start date of the current week

3.  Check the weekly log to avoid duplicate survey creation

4.  Import the QSF template and save the survey ID, or resume a pending
    import

5.  Activate the survey and confirm publication

6.  Record creation in the weekly log and clear the pending ID

## Error handling

The function stops with a clear message when required parameters or API
key are missing. If the survey already exists for the target week, the
function returns invisibly with NULL to avoid duplicate creation. If
activation or publication fails, the imported survey ID is saved for a
retry. The `CreateSurvey` entry is written after Qualtrics confirms
publication of that ID.

## See also

`get_weekly_log`, `get_survey_qsf`, `create_survey_qsf`,
`write_to_weekly_log`

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_create_weekly_survey()
qualtrics_create_weekly_survey(current_date = as.Date("2025-01-20"))
} # }
```
