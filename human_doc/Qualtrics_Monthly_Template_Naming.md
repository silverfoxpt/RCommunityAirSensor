# Monthly Qualtrics template tags and export columns

Use this guide when editing the hosted template for the Monthly Air Sensor Data Check. The package uses Qualtrics question IDs to update the template, export tags to find response columns, and matrix row labels to identify the monitor or issue. [SOP F1c revision 5](F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx)

## Set the question names

In the Qualtrics survey builder, edit the question number shown on the question to set its export name. For example, the PurpleAir site check uses `PATQuestion1`. The question's internal ID is `QID1`, and Qualtrics exposes the export name as `DataExportTag` in its question definition. Row-level export tags can change the resulting column names, so verify the headers from a test submission after editing a matrix. [Qualtrics question numbers](https://www.qualtrics.com/support/survey-platform/survey-module/editing-questions/formatting-questions/) · [Question definition schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/get-questions-response/) · [Matrix row export tags](https://www.qualtrics.com/support/survey-platform/survey-module/question-options/recode-values/)

For monitor questions, keep `CSV/Imports/MonthlyUpdateQuestion.csv` in the upload folder aligned with the hosted template. Use the shipped file as the list of supported tags, including `PATQuestion`, `PAHQuestion`, and `PADQuestion` for PurpleAir, and `CTQuestion`, `CHQuestion`, and `CDQuestion` for Clarity. The complete tags include a number, such as `PATQuestion1` or `CHQuestion1`. Keep the spelling and capitalization exact. Give each question a distinct tag that does not contain another configured tag, because the report matches tags within exported names. [Packaged question list](../inst/extdata/CSV/Imports/MonthlyUpdateQuestion.csv) · [Report lookup](../R/Qualtrics_Monthly_GenerateReport.R#L56)

| Column in `MonthlyUpdateQuestion.csv` | What to enter |
| --- | --- |
| `QuestionID` | The question's internal Qualtrics ID, such as `QID1`. The updater uses this ID to find the question. |
| `SensorType` | `PurpleAir` or `Clarity`, matching the sensor group for the matrix. |
| `QuestionTag` | The question's base export name, such as `PATQuestion1`. The exported matrix row can have a suffix, as in `PATQuestion1_1`. |
| `QuestionColumnName` | The label shown in the monthly PDF table, such as `Site Check`. |
| `NotNormalAnswer` | Keep this header from the package template. The shipped question list leaves its values blank. |

```csv
QuestionID,SensorType,QuestionTag,QuestionColumnName,NotNormalAnswer
QID1,PurpleAir,PATQuestion1,Site Check,
QID35,Clarity,CHQuestion1,Overall Status,
```

Keep the two follow-up questions used by the updater. `QID66` uses the export name `Unresolve` for the resolution answer, and `QID67` uses `UnresolveNotes` for the explanation. For example, the exported columns `Unresolve_3` and `UnresolveNotes_3` can carry a `Yes` answer and its note for the same issue. The report associates both columns with the issue details in the question map. Use the `Yes` and `No` answer labels for the resolution question. [Monthly follow-up updater](../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L230) · [Resolution and note lookup](../R/Qualtrics_Monthly_GenerateReport.R#L81)

## Check the matrix row labels and saved CSVs

The template updater fills the matrix rows from the monitor snapshot and the issue log. A monitor label uses `DeviceID, DeviceType, Site`. Both follow-up questions use `OriginDate, DeviceID, SiteName, Reason` for the issue label. Use commas followed by one space and keep commas out of the individual values, including site labels. Use `YYYY-MM-DD` for the issue date, the device ID from the tracking workbook, and the reason recorded in `UnresolvedMonitor.csv`. The report matches a follow-up by its date, device ID, and reason. [Monitor row builder](../R/Qualtrics_Helper_LogicAndFlow.R#L114) · [Follow-up row builder](../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L114) · [Description parser](../R/Qualtrics_Helper_Secondary.R#L795)

For an April 2026 test submission, retrieval saves `Qualtrics_Monthly_Response_monthOf_2026-04-01.csv` and `QuestionDescription_monthOf_2026-04-01.csv` under `CSV/Qualtrics/Monthly/` in the upload folder. Keep the standard response columns `RecipientEmail`, `RecordedDate`, and `EndDate`. Retrieval uses `RecipientEmail` and `RecordedDate` to keep the latest submission per recipient. The report uses `RecipientEmail` to match the analyst roster and `EndDate` for the report subtitle. `ResponseId` is the standard identifier for the submission. [Monthly retrieval](../R/Qualtrics_Monthly_RetrieveSurvey.R#L109) · [Monthly report](../R/Qualtrics_Monthly_GenerateReport.R#L208)

Check that each answer column in the response CSV matches a `qname` in the question-description CSV. The `sub` field identifies the matrix row. Here is a matching pair based on the offline April example. The suffixes `_1` and `_3` identify exported matrix rows. The sensor and issue details are in `sub`. [Offline example](../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R#L200) · [qualtRics column map](https://docs.ropensci.org/qualtRics/reference/extract_colmap.html)

**Response CSV excerpt**

```csv
RecordedDate,EndDate,ResponseId,RecipientEmail,PATQuestion1_1,Unresolve_3,UnresolveNotes_3
2026-04-18 11:00:00,2026-04-18 11:00:00,R_MQEleven2026,analyst@example.test,Online,Yes,Reconnected at site
```

**Question-description CSV excerpt**

```csv
qname,sub
RecipientEmail,
PATQuestion1_1,"555901, PurpleAir, April site"
Unresolve_3,"2026-03-01, 555901, April site, HealthFail"
UnresolveNotes_3,"2026-03-01, 555901, April site, HealthFail"
```

## Interpret the parser warnings

The current report reads the question-description table once as three-field monitor labels and again as four-field follow-up labels. A valid mixed export can still trigger `Expected 3 pieces` or `Expected 4 pieces` warnings because it contains both kinds of rows and metadata rows with an empty `sub`. In the offline April example, the report data retained `Online` for monitor `555901` and associated `Yes` and `Reconnected at site` with its March issue. After editing the template, verify the generated column names and check that one known monitor answer and one follow-up answer and note reach the correct report rows. [Recorded warnings and results](../verification/MONTHLY_QUALTRICS/MQ-F11.md)
