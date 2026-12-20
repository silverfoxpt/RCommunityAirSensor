# Create a new Qualtrics survey

Create a new survey resource in Qualtrics using the survey-definitions
endpoint.

## Usage

``` r
create_survey(
  qualtrics_api_key,
  surveyName,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- surveyName:

  Character string with the desired survey name.

- base_url:

  Character string for Qualtrics base URL. Defaults to the USF
  datacenter.

## Value

Parsed JSON response from Qualtrics as a list.
