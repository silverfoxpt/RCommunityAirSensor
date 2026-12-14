# MQ-F11 Mixed question descriptions emit report parsing warnings

**Status. Closed with operator documentation.** The user chose to keep the parser behavior and document the monthly template tags, export columns, and warnings for future editors. MQ-I08 passed its report-data checks and emitted three warnings while parsing the question descriptions. [User decision](../DECISION_LOG.md#monthly-template-export-naming) · [Template naming guide](../../human_doc/Qualtrics_Monthly_Template_Naming.md) · [MQ-I08 run](../TEST_SUITE/monthly-qualtrics-mq-i08.log)

The report reads the full column map twice. The monitor pass expects three fields in `sub`, while the unresolved-issue pass expects four. Both passes also see metadata such as `RecipientEmail`, where `sub` is empty. For example, `555901, PurpleAir, April site` is a three-field monitor description. The March follow-up description `2026-03-01, 555901, April site, HealthFail` has four fields. The monitor pass warns that it discarded the fourth field of the follow-up rows. The unresolved-issue pass recovers `HealthFail` and warns about missing fields in the metadata and monitor rows. [Description parser](../../R/Qualtrics_Helper_Secondary.R#L777) · [Report collector](../../R/Qualtrics_Monthly_GenerateReport.R#L60)

In the tested report, monitor `555901` retained `Online`, and the March issue retained `Yes` with the note `Reconnected at site`. [Report test](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R) · [Results](../TEST_SUITE/RESULTS.md#monthly-qualtrics-historical-report)

MQ-I10 reproduced all three warnings in a current-month run with three metadata fields, six monitor questions and two follow-up questions. The April issue and its `No` answer and follow-up note matched the fixture, and the written tracker retained the April issue and added the expected May issue. [MQ-I10 run](../TEST_SUITE/monthly-qualtrics-mq-i10.log) · [MQ-I10 results](../TEST_SUITE/RESULTS.md#mq-i10-current-report-carries-issues-forward)

MQ-I11 reproduced all three warnings on the initial April report, with three metadata fields, one monitor question and two follow-up questions. The attachment and send-log checks passed. The repeat exited without another render or parser warning. [MQ-I11 run](../TEST_SUITE/monthly-qualtrics-mq-i11.log) · [MQ-I11 results](../TEST_SUITE/RESULTS.md#mq-i11-confirmed-email-submission-and-duplicate-suppression)

MQ-I12 reproduced all three warnings on each of its two April attempts. Both attempts reached SMTP2GO submission, raised their expected errors and preserved the saved inputs and log. [MQ-I12 run](../TEST_SUITE/monthly-qualtrics-mq-i12.log) · [MQ-I12 results](../TEST_SUITE/RESULTS.md#mq-i12-http-200-without-a-successful-email)

MQ-I13 reproduced the same three warnings while collecting the saved April report data. The report reached the renderer and surfaced its injected error before submission or logging. [MQ-I13 run](../TEST_SUITE/monthly-qualtrics-mq-i13.log) · [MQ-I13 results](../TEST_SUITE/RESULTS.md#mq-i13-render-failure-stops-email-submission)

MQ-I14 reproduced the same three warnings in the installed package with the full monthly question set. The successful render passed the April subtitle, device ID and site code checks in the actual PDF. [MQ-I14 run](../TEST_SUITE/monthly-qualtrics-mq-i14.log) · [MQ-I14 results](../TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally)

MQ-B03 reproduced the same three warnings with six follow-up descriptions spanning three issues for one device. The report-data checks verified that each note and resolution reached its intended issue, including the note on the resolved March row. [MQ-B03 run](../TEST_SUITE/monthly-qualtrics-mq-b03.log) · [MQ-B03 results](../TEST_SUITE/RESULTS.md#mq-b03-report-data-associates-a-resolved-repeat-issue-with-its-note)

MQ-B04 reproduced the same three warnings while rendering the May PDF. The PDF signature and both June follow-up checks passed. The original tracker assertion was revised after the user clarified that the issue log may retain resolved rows. [MQ-B04 run](../TEST_SUITE/monthly-qualtrics-mq-b04.log) · [MQ-F04](MQ-F04.md)
