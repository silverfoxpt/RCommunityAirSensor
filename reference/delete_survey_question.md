# Delete a Qualtrics survey question

Delete a Qualtrics survey question

## Usage

``` r
delete_survey_question(
  qualtrics_api_key,
  surveyID,
  questionID,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- surveyID:

  Survey identifier.

- questionID:

  Question identifier to delete.

- base_url:

  Character string for Qualtrics base URL.

## Value

Parsed response invisibly.
