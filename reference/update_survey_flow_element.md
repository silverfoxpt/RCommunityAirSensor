# Update a survey flow element

Update a survey flow element

## Usage

``` r
update_survey_flow_element(
  qualtrics_api_key,
  surveyID,
  flowID,
  jsonBody,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- surveyID:

  Survey identifier.

- flowID:

  Flow element identifier.

- jsonBody:

  A list payload for the flow element update.

- base_url:

  Character string for Qualtrics base URL.

## Value

Parsed response invisibly.
