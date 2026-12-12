# Lessons from fixing tests

| Issue | Reusable lesson |
| --- | --- |
| [ISSUE-06](TESTING_ISSUES.md#issue-06-metadata-assertions-allow-empty-or-duplicate-results) | Assert the exact identifiers and their expected multiplicity when selection matters. A membership check can accept extra copies and `all()` returns true on an empty result. Sort both sides if order carries no meaning. |
| [ISSUE-07](TESTING_ISSUES.md#issue-07-the-missing-api-key-test-inherits-local-configuration) | Set every relevant environment variable in the case, including an explicitly empty value for missing-configuration tests. Fix the clock and use literal dates for competing log entries. A sanitized suite runner can conceal test dependencies on startup state. |
| [ISSUE-08](TESTING_ISSUES.md#issue-08-email-attachment-test-uses-the-production-encoding-as-its-oracle) | Use a known input and literal expected output when testing serialization. Bytes `abc` encode to `YWJj`. Allocate the fixture in a case-scoped temporary directory and write exact bytes when line endings affect the output. |
| [ISSUE-09](TESTING_ISSUES.md#issue-09-download-replays-share-setup-and-check-mostly-file-shape) | Keep the replay, outputs, mock settings and assertions in one scoped scenario. Compare readings with their provider fixture using the device ID and frequency. Read measurement columns with their intended types and preserve timestamp strings when the fixture already uses the output format. |
| [ISSUE-11](TESTING_ISSUES.md#issue-11-timestamp-test-checks-offset-shape-only) | A timestamp formatting test should assert the exact localized clock time and offset for a known instant. A shape check can pass even when the reading moves to another hour. |
| [ISSUE-12](TESTING_ISSUES.md#issue-12-archive-checks-miss-month-end-and-unmatched-references) | Test both early and late reference days for monthly behavior. Assert the exclusive endpoint on the outgoing request and the inclusive last date in the archive name. Exercise zero matches independently from a provider error or a successful join. |
| [Clarity workbook membership](../verification/CLARITY_TRACKING/RESULTS.md) | Use separate examples for an unlisted ID, a listed but ineligible ID, and an eligible ID. Verify which IDs appear in the warning and which readings actually reach the archive. |

[Execution evidence](../verification/TEST_SUITE/RESULTS.md) records the test fixes and the production defects detected by the new regressions.
