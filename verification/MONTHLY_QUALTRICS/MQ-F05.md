# MQ-F05 Snapshot helper return differs from its help

**Status. Closed with a help correction.** The user requested documenting the existing `invisible(TRUE)` return after a successful copy. [Decision](../DECISION_LOG.md#monthly-snapshot-helper-return-value) · [Package help](../../man/copy_original_QAMonitorFile.Rd) · [Verification](../TEST_SUITE/RESULTS.md#mq-f05-snapshot-helper-help)

The old help documented `NULL`. An isolated R 4.4.2 probe copied a synthetic workbook to the expected `2026-05-01` filename and observed `value = TRUE` and `visible = FALSE`. The monthly updater calls the helper for the copy and continues on success. [Original probe](../TEST_SUITE/monthly-qualtrics-snapshot-return.log) · [Helper return](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L64) · [Caller](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L202)
