# Get survey flow

Retrieve the flow object (survey structure) for a given survey.

## Usage

``` r
get_survey_flow(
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

Parsed JSON response as a list.
