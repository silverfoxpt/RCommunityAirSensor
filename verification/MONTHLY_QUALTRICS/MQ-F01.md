# MQ-F01 Monthly report with several analysts

**Status. Fixed and verified at the file readers.** The user approved an explicit error when the monthly workflow reads input with two or more analysts. [User decision](../DECISION_LOG.md#enforce-the-monthly-one-analyst-rule) · [Execution evidence](../TEST_SUITE/RESULTS.md#mq-f01-monthly-one-analyst-validation)

Retrieval keeps the latest response per recipient. With two recipients, the report previously received both answers for each mapped monitor question and could fail where it expected one value. This failure mode was identified by source inspection. [Retrieval](../../R/Qualtrics_Monthly_RetrieveSurvey.R#L109) · [Report collector](../../R/Qualtrics_Monthly_GenerateReport.R#L56)

The sender and report use the checked monthly roster reader. It reports the number of `Analyst` rows and the path to `MainPersonnel.csv`. The saved response reader reports the count of distinct nonblank `RecipientEmail` values and the path to the export when it contains more than one analyst. Both reader regressions passed against synthetic files. [Reader tests](../../tests/testthat/test-Qualtrics_Helper_Secondary.R) · [Mutation results](../MUTATION_REPORT.md#mq-f01-one-analyst-input-validation)
