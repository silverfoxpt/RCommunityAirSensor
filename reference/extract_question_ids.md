# Extract question IDs from a survey

Extract question IDs from a survey

## Usage

``` r
extract_question_ids(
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

A character vector of question IDs.
