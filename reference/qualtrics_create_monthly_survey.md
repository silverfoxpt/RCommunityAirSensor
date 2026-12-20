# Create monthly QA survey in Qualtrics from a QSF template

Creates a new monthly Quality Assurance survey in Qualtrics using a
stored QSF template, activates and publishes the survey, and records its
completed creation in the monthly log. This is a high-level workflow
intended to be called by scheduled package tasks; it does not perform
interactive package-level dependency loading.

## Usage

``` r
qualtrics_create_monthly_survey(
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  template_id = Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID"),
  directory_id = Sys.getenv("QUALTRICS_DIRECTORY_ID"),
  library_id = Sys.getenv("QUALTRICS_LIBRARY_ID"),
  message_id = Sys.getenv("QUALTRICS_MESSAGE_ID"),
  current_date = Sys.Date(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER")
)
```

## Arguments

- qualtrics_api_key:

  Character. Qualtrics API key. Defaults to
  `Sys.getenv("QUALTRICS_API_KEY")`.

- template_id:

  Character. Qualtrics QSF template id. Defaults to
  `Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID")`.

- directory_id:

  Character. Compatibility argument. Configure the directory in
  [`qualtrics_send_monthly_survey()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_send_monthly_survey.md).

- library_id:

  Character. Compatibility argument. Configure the message library in
  [`qualtrics_send_monthly_survey()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_send_monthly_survey.md).

- message_id:

  Character. Compatibility argument. Configure the message in
  [`qualtrics_send_monthly_survey()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_send_monthly_survey.md).

- current_date:

  Date. Reference date to derive the target month. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- upload_root_folder:

  Root folder for the monthly and template-update logs. Defaults to
  `UPLOAD_ROOT_FOLDER`.

## Value

Invisibly returns the survey ID (character) after publication. Returns
NULL invisibly if the target month already has a `CreateSurvey` entry.

## Details

**Run:**

1.  **Validation**: Checks required API and template identifiers are
    provided

2.  **Log check**: Verifies whether a survey for the target month
    already exists in the monthly log to avoid duplicate creation and
    requires at least one successful `UpdateMonthlyTemplate` entry in
    that calendar month before a new import.

3.  **Survey import**: Imports the QSF template and saves the new survey
    ID in a per-month pending file under `CSV/Exports`. A retry reuses
    that ID.

4.  **Activation and publication**: Activates the survey and confirms
    publication

5.  **Logging**: Records `CreateSurvey` after publication and removes
    the pending file

**Notes:** This function assumes helper functions such as
[`get_monthly_log()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_monthly_log.md),
[`check_exist_in_log()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/check_exist_in_log.md),
[`get_survey_qsf()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_survey_qsf.md),
[`create_survey_qsf()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_survey_qsf.md),
[`write_to_monthly_log()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_monthly_log.md),
[`set_qualtrics_survey_active()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/set_qualtrics_survey_active.md),
and
[`publish_survey()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/publish_survey.md)
are available in the package.

## Error handling

The function stops with a clear error message if required parameters
such as `qualtrics_api_key` or `template_id` are missing or empty, or if
a new import lacks a successful template update for the target month. It
also assumes that the helper functions mentioned above handle their own
API errors and raise informative errors on failure.

## See also

[`get_survey_qsf`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_survey_qsf.md),
[`create_survey_qsf`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_survey_qsf.md),
[`publish_survey`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/publish_survey.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Configure QUALTRICS_API_KEY and QUALTRICS_MONTHLY_TEMPLATE_ID first.
qualtrics_create_monthly_survey()
} # }
```
