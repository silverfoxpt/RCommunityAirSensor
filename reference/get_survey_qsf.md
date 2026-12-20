# Get survey QSF (full survey definition)

Downloads the full QSF representation of a survey and replaces the
SurveyName entry with `newSurveyName` in the returned object (useful for
cloning).

## Usage

``` r
get_survey_qsf(
  qualtrics_api_key,
  surveyID,
  newSurveyName,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- surveyID:

  Survey identifier.

- newSurveyName:

  Character string to replace `SurveyEntry$SurveyName`.

- base_url:

  Character string for Qualtrics base URL.

## Value

A list representing the QSF (survey definition) with modified name.
