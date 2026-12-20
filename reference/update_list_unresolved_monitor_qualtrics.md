# Update an unresolved-monitor matrix question in a Qualtrics survey

Fetches the existing question payload, constructs rows from the
unresolved monitor log, and updates the question using the project's
Qualtrics helper utilities. This function keeps the existing answers and
display logic by default.

## Usage

``` r
update_list_unresolved_monitor_qualtrics(
  qualtrics_api_key = Sys.getenv("QUALTRICS_API_KEY"),
  surveyId = Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID"),
  unresolveQuestionID,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  Character. Qualtrics API key. Default reads
  Sys.getenv("QUALTRICS_API_KEY").

- surveyId:

  Character. Qualtrics survey ID. Default reads
  Sys.getenv("QUALTRICS_MONTHLY_TEMPLATE_ID").

- unresolveQuestionID:

  Character. Qualtrics question ID to update (e.g. "QID66").

- root_folder:

  Root folder for the unresolved-monitor list. Defaults to
  `UPLOAD_ROOT_FOLDER`.

- base_url:

  HTTPS origin used for both reading and updating the question. Defaults
  to `https://usf.az1.qualtrics.com`.

## Value

`invisible(TRUE)` after the question update succeeds.

## Details

The function expects helper utilities to exist in the package namespace:
[`get_single_qualtrics_question()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_single_qualtrics_question.md),
[`get_unresolved_monitor_log()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_unresolved_monitor_log.md),
[`custom_configure_matrix_question_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/custom_configure_matrix_question_qualtrics.md)
and
[`modify_qualtrics_question()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/modify_qualtrics_question.md).
