# Retrieve monthly Qualtrics survey responses

Monthly report generation uses a saved response table and a question
description file. The function fetches the Qualtrics export and saves
its question descriptions alongside the latest submission per recipient
email.

## Usage

``` r
qualtrics_retrieve_monthly_response(
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  surveyId = NULL,
  current_date = Sys.Date()
)
```

## Arguments

- upload_root_folder:

  Character. Root folder where CSV files will be saved. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- surveyId:

  Character or NULL. If provided, this survey id will be used instead of
  looking it up from the monthly log. The selected month still requires
  a `SendSurvey` log entry.

- current_date:

  Date. Date used to determine the target month. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

## Value

Invisibly returns a list with character paths `main` (responses) and
`question_desc` (the question map), or `NULL` if the survey has yet to
be sent.

## Details

Retrieval requires a `SendSurvey` entry for the selected month. The
function selects submissions by `RecordedDate`, writes both CSVs to
`CSV/Qualtrics/Monthly/` under the upload root, and records their names
in the monthly log. A successful fetch replaces existing CSVs for that
month.

During package setup,
[`setup_helper()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_helper.md)
saves `QUALTRICS_API_KEY` and `QUALTRICS_BASE_URL`. Restart R after
setup to load the saved settings. Retrieval uses and preserves both
settings.

**Data processing details:**

- If multiple `RecipientEmail*` columns are present, extra columns are
  removed and the first `RecipientEmail` column is used.

## Error handling

The function stops with a clear message if `upload_root_folder` or the
session's `QUALTRICS_API_KEY` is missing or empty. If the export returns
no response rows, it raises an error before writing either CSV or
recording retrieval.

## See also

[`qualtrics_send_monthly_survey()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_send_monthly_survey.md),
[`qualtrics_generate_monthly_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_generate_monthly_report.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# After the analyst submits a response for the selected month.
files <- qualtrics_retrieve_monthly_response(current_date = as.Date("2026-06-01"))
files$main
} # }
```
