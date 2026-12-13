# MQ-F11 Mixed question descriptions emit report parsing warnings

**Status. Open.** MQ-I08 passed its report-data checks and emitted three warnings while parsing the question descriptions. The earlier date regression also reported a warning from this parser. [MQ-I08 run](../TEST_SUITE/monthly-qualtrics-mq-i08.log) · [Earlier date regression](../F20/date-regression-after.log)

The report reads the full column map twice. The monitor pass expects three fields in `sub`, while the unresolved-issue pass expects four. Both passes also see metadata such as `RecipientEmail`, where `sub` is empty. For example, `555901, PurpleAir, April site` is a three-field monitor description. The March follow-up description `2026-03-01, 555901, April site, HealthFail` has four fields. The monitor pass warns that it discarded the fourth field of the follow-up rows. The unresolved-issue pass recovers `HealthFail` and warns about missing fields in the metadata and monitor rows. [Description parser](../../R/Qualtrics_Helper_Secondary.R#L777) · [Report collector](../../R/Qualtrics_Monthly_GenerateReport.R#L60)

In the tested report, monitor `555901` retained `Online`, and the March issue retained `Yes` with the note `Reconnected at site`. [Report test](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R) · [Results](../TEST_SUITE/RESULTS.md#monthly-qualtrics-historical-report)
