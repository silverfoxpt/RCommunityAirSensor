# Update the Qualtrics weekly template survey

Updates the weekly Qualtrics template survey by refreshing the
configured matrix questions for PurpleAir and Clarity sensor groups and
writing a completion entry to the weekly update log.

## Usage

``` r
qualtrics_update_weekly_template_survey(
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  survey_id = Sys.getenv("QUALTRICS_WEEKLY_TEMPLATE_ID"),
  question_ids = c(Sys.getenv("WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID"),
    Sys.getenv("WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID"),
    Sys.getenv("WEEKLY_QUALTRICS_TEMPLATE_PA_Q3_ID"),
    Sys.getenv("WEEKLY_QUALTRICS_TEMPLATE_CL_Q1_ID"),
    Sys.getenv("WEEKLY_QUALTRICS_TEMPLATE_CL_Q2_ID"),
    Sys.getenv("WEEKLY_QUALTRICS_TEMPLATE_CL_Q3_ID")),
  sensor_types = c(rep("PurpleAir", 3), rep("Clarity", 3)),
  log_date = Sys.Date(),
  action_label = "UpdateWeeklyTemplate",
  log_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  upload_root_folder = log_root_folder,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  Character. Qualtrics API key. Defaults to
  `Sys.getenv("QUALTRICS_API_KEY")`.

- survey_id:

  Character. Qualtrics weekly template survey ID. Defaults to
  `Sys.getenv("QUALTRICS_WEEKLY_TEMPLATE_ID")`.

- question_ids:

  Character vector of Qualtrics question IDs to update. Defaults to the
  weekly template question IDs from environment variables.

- sensor_types:

  Character vector of sensor types aligned with `question_ids`. Defaults
  to three `"PurpleAir"` values followed by three `"Clarity"` values.

- log_date:

  Date used when writing the completion log entry. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- action_label:

  Character action label written to the log. Defaults to
  `"UpdateWeeklyTemplate"`.

- log_root_folder:

  Default for `upload_root_folder`. Defaults to `UPLOAD_ROOT_FOLDER`.

- upload_root_folder:

  Root folder for the personnel and monitor snapshot and the update log.

- base_url:

  HTTPS origin used for all template question requests. Defaults to
  `https://usf.az1.qualtrics.com`.

## Value

NULL. Called for side effects (snapshot creation, Qualtrics API updates,
and logging).

## Details

**Run:**

1.  **Validation**: Checks that the API key, survey ID, and question
    inputs are available.

2.  Reuses the current month's tracking workbook snapshot in
    `CSV/QATimeshift/` or copies `CAMNMonitorTracking.xlsx` from
    `RECORDS_ROOT_FOLDER` if the snapshot is missing.

3.  **Question updates**: Calls
    [`custom_update_matrix_question_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/custom_update_matrix_question_qualtrics.md)
    for each question ID and sensor type pair.

4.  **Logging**: Records completion through
    [`write_to_weekly_template_update_log()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_weekly_template_update_log.md).

**Data processing details:**

- Uses six configured question IDs, grouped into three PurpleAir
  questions and three Clarity questions by default.

- Preserves the current question structure and delegates the Qualtrics
  update logic to the helper function.

## Error handling

Stops with clear messages if the API key or survey ID is missing, if the
question and sensor vectors are empty or different lengths, or if any
question ID is missing. If a snapshot is needed and the workbook cannot
be copied, the function stops before updating Qualtrics.

## See also

[`custom_update_matrix_question_qualtrics`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/custom_update_matrix_question_qualtrics.md),
[`write_to_weekly_template_update_log`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_weekly_template_update_log.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_update_weekly_template_survey()
} # }
```
