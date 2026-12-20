# Create a new question in a Qualtrics survey

Create a new question in a Qualtrics survey

## Usage

``` r
create_new_qualtrics_question(
  qualtrics_api_key,
  jsonBody,
  surveyID,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- jsonBody:

  A list representing the question payload (see Qualtrics API docs).

- surveyID:

  Survey identifier.

- base_url:

  HTTPS origin for the Qualtrics datacenter. Defaults to
  `https://usf.az1.qualtrics.com`.

## Value

Parsed JSON response invisibly.
