# Update a matrix question on Qualtrics

Retrieve an existing matrix question, update its choices/answers and
optional display logic, then push the update back to Qualtrics.

## Usage

``` r
custom_update_matrix_question_qualtrics(
  qualtrics_api_key,
  surveyID,
  questionID,
  sensorType = NULL,
  newQuestionText = NA,
  applyEmailLogic = TRUE,
  applyNewAnswer = TRUE,
  answer_choices = c("Yes", "No"),
  DEBUG = FALSE,
  root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  Character. API key or key identifier used by the package's Qualtrics
  helper functions.

- surveyID:

  Character. Survey identifier.

- questionID:

  Character. Question identifier within the survey.

- sensorType:

  Optional character. Sensor type used to build question rows.

- newQuestionText:

  Character or NA. Optional replacement question text.

- applyEmailLogic:

  Logical. If TRUE, email display logic will be applied.

- applyNewAnswer:

  Logical. If TRUE, answers will be set/updated.

- answer_choices:

  Character vector. Answer choices to apply (defaults to Yes/No).

- DEBUG:

  Logical. If TRUE, prints a brief update message.

- root_folder:

  Root folder for the personnel and monitor snapshot. Defaults to
  `UPLOAD_ROOT_FOLDER`.

- base_url:

  HTTPS origin used for both reading and updating the question. Defaults
  to `https://usf.az1.qualtrics.com`.

## Value

NULL (called for side effects). Invisibly returns NULL on success.
