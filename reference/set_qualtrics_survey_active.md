# Set a survey active

Toggle a survey's `isActive` flag to TRUE.

## Usage

``` r
set_qualtrics_survey_active(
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

Parsed response invisibly.
