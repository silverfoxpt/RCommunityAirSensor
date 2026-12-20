# Update the Qualtrics monthly template survey

High-level workflow to update matrix questions in the monthly Qualtrics
template survey. The function reads a shortlist of question IDs and
sensor types, updates matrix questions without altering display logic or
answers, updates unresolved monitor list questions, copies a QA backup
of the monitor-tracking workbook, and logs the update.

## Usage

``` r
qualtrics_update_monthly_template_survey(
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  surveyId = Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID"),
  questionShort = NULL,
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  Character. Qualtrics API key. Defaults to
  Sys.getenv("QUALTRICS_API_KEY").

- surveyId:

  Character. Qualtrics survey ID. Defaults to
  Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID").

- questionShort:

  Optional tibble. If provided, used instead of calling
  [`get_monthly_question_shortlist()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_monthly_question_shortlist.md).

- upload_root_folder:

  Root folder for the snapshot, question shortlist, unresolved-monitor
  list, and update log. Defaults to `UPLOAD_ROOT_FOLDER`.

- base_url:

  HTTPS origin used for all template question requests. Defaults to
  `https://usf.az1.qualtrics.com`.

## Value

`invisible(TRUE)` after the template updates and the log write succeed.

## Details

**Run:**

1.  **Configuration**: Uses the supplied credentials and survey ID or
    their environment defaults.

2.  **QA backup**: Copies the original monitor tracking workbook via
    [`copy_original_QAMonitorFile()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/copy_original_QAMonitorFile.md).

3.  **Shortlist import**: Loads the monthly question shortlist using
    [`get_monthly_question_shortlist()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_monthly_question_shortlist.md)
    (or accepts an override).

4.  **Question updates**: Updates matrix questions using
    [`custom_update_matrix_question_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/custom_update_matrix_question_qualtrics.md)
    and unresolved-monitor questions using
    [`update_list_unresolved_monitor_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/update_list_unresolved_monitor_qualtrics.md).

5.  **Logging**: Writes an entry via
    [`write_to_monthly_template_update_log()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/write_to_monthly_template_update_log.md).

**Data processing details:**

- Expects
  [`get_monthly_question_shortlist()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_monthly_question_shortlist.md)
  to return a tibble with columns `QuestionID` and `SensorType`.

## Error handling

Stops with clear messages if required helper functions are missing or if
the question shortlist does not contain required columns.

## See also

[`copy_original_QAMonitorFile`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/copy_original_QAMonitorFile.md),
[`update_list_unresolved_monitor_qualtrics`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/update_list_unresolved_monitor_qualtrics.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_update_monthly_template_survey()
} # }
```
