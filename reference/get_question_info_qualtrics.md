# Extract question text and export tag for a survey

Returns a two-column tibble with `QuestionText` and `DataExportTag` for
all questions in the survey. HTML tags are removed from question text.

## Usage

``` r
get_question_info_qualtrics(
  qualtrics_api_key,
  surveyID,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- surveyID:

  Survey identifier.

- base_url:

  Character string for Qualtrics base URL.

## Value

A tibble with columns `QuestionText` and `DataExportTag`.
