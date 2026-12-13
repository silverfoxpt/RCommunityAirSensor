# MQ-F01 Monthly report with several analysts

The user confirmed one analyst for the current monthly workflow. A rule for selecting among several analysts' answers is outside the current scope. [User decision](../DECISION_LOG.md#monthly-qualtrics-acceptance-requirements)

Source review shows that retrieval keeps the latest response per recipient and the collector can supply an entire column of retained answers to an individual monitor calculation. With two retained rows, that can supply a vector where the per-monitor operation expects one value. This was identified by inspection and has not been reproduced in a multi-analyst workflow. [Retrieval](../../R/Qualtrics_Monthly_RetrieveSurvey.R#L113) · [Report collector](../../R/Qualtrics_Monthly_GenerateReport.R#L56)

The current planned retrieval and reporting cases use one analyst. If the workflow expands, establish the report's answer-selection policy before adding a multi-analyst regression. [Monthly test plan](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#open-findings-and-coverage-limits)
