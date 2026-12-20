# Get Qualtrics survey definition

Retrieve the survey definition for a given survey ID.

## Usage

``` r
get_qualtrics_survey(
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
