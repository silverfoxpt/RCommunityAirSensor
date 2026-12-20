# Create a survey from QSF data

Uploads the definition as a QSF file using the Qualtrics Import Survey
API. The multipart survey name comes from `SurveyEntry$SurveyName`.

## Usage

``` r
create_survey_qsf(
  qualtrics_api_key,
  qsfData,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- qsfData:

  A QSF definition list as returned by
  [`get_survey_qsf()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/get_survey_qsf.md).

- base_url:

  Character string for Qualtrics base URL.

## Value

The new survey ID as a character string.
