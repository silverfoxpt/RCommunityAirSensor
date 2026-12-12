# Warn and skip unlisted Clarity datasource IDs

Date 2026-12-12. Baseline `9e32317`, Windows and R 4.4.2. The user requested a warning when Clarity returns data for sensors absent from the tracking spreadsheet, with those rows excluded from the archives. The monthly workflow checks datasource IDs against the selected workbook's monitor and reference sheets. Each frequency's warning lists each unlisted ID once. Listed IDs still follow the existing export selection rules.

The reference splitter now returns an empty list when no tracked reference matches. A batch with usable tracked sensor readings can write those files and complete normally with an empty reference archive. Policies for absent readings from a configured sensor or an incomplete metric series remain open.

| Case | Independent expectation |
| --- | --- |
| TC-CLARITY-TRACKING-001 | With a real scratch workbook, repeated unlisted sensor rows and an unlisted reference produce one warning listing the two IDs. A listed but ineligible monitor is omitted from that warning. The single eligible sensor CSV contains the fixture reading, the reference directory is empty, and the log contains the expected April completion. |
| TC-CLARITY-TRACKING-002 | With only a nonmatching observation, the reference splitter returns a list of length zero. |
| Recorded Clarity replay | Both frequencies warn for the same two IDs absent from the workbook. Exact tracked sensor and reference file and data checks still pass. |
| TC-F07-007 | Failed provider reports still surface the provider reason, preserve the prior log and remain retryable. The test's workbook mocks now supply both ID sources. |

## Execution

- The original source with the new tests failed in both no-match paths. [Before](before.log)
- The focused run verified the new cases and records-folder routing. The earlier Clarity request-end and filename assertions still failed. [Focused run](focused.log)
- The final full run verified the new cases, the updated replay warning assertions, and the retry regression. It reported the five remaining assertions for the timestamp, month-end filenames and exclusive request endpoint from the prior review. [Full run](final.log)
- Both updated help pages passed `tools::checkRd()` using the package's declared UTF-8 encoding.

The runs used `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy>` with local mocks and a tracked-only package copy. The focused and before runs used `^(Download_(Clarity|HelperClarity)|Records_Folder)$` as the filter. [Runner](../F01/run_tests.R)
