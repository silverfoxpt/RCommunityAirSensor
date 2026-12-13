# MQ-F06 QSF file import compatibility

**Status. Need reverify.** The helper uses the documented Import Survey API. The unit and workflow replays passed offline. Live compatibility of the API-exported QSF with the import endpoint is tracked in the live check category. [Live check needed](../FINDINGS.md#live-check-needed) · [Unit run](../TEST_SUITE/monthly-qualtrics-qsf-import-unit.log) · [MQ-I03 run](../TEST_SUITE/monthly-qualtrics-mq-i03.log)

The template updater changes questions in the hosted Qualtrics template. The separate create workflow downloads the definition that is present at the time and uploads it as a new survey for the month. It preserves the downloaded questions and settings and uses the new survey ID for that month's responses. [User clarification](../DECISION_LOG.md#template-update-and-survey-creation-are-separate)

The baseline `f5980bc` edited `SurveyEntry.SurveyName` in memory and sent the complete QSF object as JSON to `POST /API/v3/survey-definitions`. That endpoint's documented JSON request requires top-level `SurveyName`, `Language`, and `ProjectCategory`. [Create Survey schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/create-survey-request-body/) · [QSF schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/survey-qsf/)

The isolated baseline probe captured that request with all three required fields absent. A schema-based mock returned HTTP 400. The workflow surfaced the error, stopped before activation and publication, and preserved both scratch monthly logs. [Baseline probe source](check-mq-i03-create-contract.R) · [Baseline run log](../TEST_SUITE/monthly-qualtrics-mq-i03-contract-probe.log)

The monthly and weekly creation workflows share the updated helper. It writes the renamed definition to a temporary `.qsf`, uploads it with the survey name and MIME type shown below, reads `result.id`, and removes the temporary file when the call exits. [Shared helper](../../R/Qualtrics_Helper_Main.R#L632) · [Weekly caller](../../R/Qualtrics_Weekly_CreateSurvey.R#L72)

## Request example

The captured request had this shape. The example abbreviates the QSF content.

```http
POST /API/v3/survey-definitions
Content-Type: application/json

{
  "SurveyEntry": {"SurveyName": "Monthly QA - May 2026"},
  "SurveyElements": [{"Element": "SQ", "PrimaryAttribute": "QID1"}]
}
```

The documented JSON body for that endpoint has a different shape. [Create Survey request body](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/create-survey-request-body/)

```json
{
  "SurveyName": "Monthly QA - May 2026",
  "Language": "EN",
  "ProjectCategory": "CORE"
}
```

The documented QSF file upload carries the complete template as a multipart file.

```text
POST /API/v3/surveys
Content-Type: multipart/form-data (schematic)

name = Monthly QA - May 2026
file = template.qsf (application/vnd.qualtrics.survey.qsf)
```

## Live reverification

The guide illustrates a QSF exported through the survey UI and warns about differences in ordinary Get Survey output. With a designated test template, confirm that Import Survey accepts the QSF returned by `GET /survey-definitions/{id}?format=qsf`, returns a distinct ID, and preserves the question choices and settings. Verify activation and publication on the new ID and confirm the source template is unchanged. Record the datacenter and the Qualtrics request IDs. [QSF export request](https://www.postman.com/qualtrics-public-apis/qualtrics-public-workspace/http-request/20176414-ce74866c-0ec2-4e65-a3d7-c1b57a8784f0) · [Qualtrics Import Survey](https://developer-docs.qualtrics.com/docs/public-api/surveys/import-survey/) · [Import body schema](https://developer-docs.qualtrics.com/docs/public-api/surveys/schemas/importsurveybody/) · [Import response schema](https://developer-docs.qualtrics.com/docs/public-api/surveys/schemas/import-survey-response/)
