# MQ-F05 Snapshot helper return differs from its help

The help for `copy_original_QAMonitorFile()` documents a `NULL` return. An isolated R 4.4.2 probe copied a synthetic workbook and observed `value = TRUE` and `visible = FALSE`. The snapshot had the expected `2026-05-01` filename. [Help](../../man/copy_original_QAMonitorFile.Rd) · [Probe log](../TEST_SUITE/monthly-qualtrics-snapshot-return.log)

The monthly updater calls this helper for the copy and proceeds based on success or an exception. The discrepancy affects callers that rely on the documented return value. The decision is whether to document the current invisible `TRUE` return or change the implementation to match the help. [Helper return](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L64) · [Caller](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L196)
