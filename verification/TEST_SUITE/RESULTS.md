# Test suite fixes

Date 2026-12-12. Baseline `3eb42ed`, Windows, R 4.4.2. The full baseline passed with existing warnings. The revised suite reported six failing assertions across five regression cases on the same production source. The strengthened metadata, credential, attachment and replay cases passed. [Baseline](baseline.log) · [Full run](full.log)

| Issue | Test change and independent expectation | Result |
| --- | --- | --- |
| ISSUE-06 | Require the literal monitor IDs and classifications and the sorted vector `A, B`. | Pass. The duplicate-shortcode mutation was detected. |
| ISSUE-07 | Use a fixed May 2 UTC clock with distinct completed and incomplete log periods and explicitly empty API keys. | Pass in the suite and in a fresh session preloaded with dummy keys. |
| ISSUE-08 | Use a scoped `report.txt` fixture containing the exact bytes `abc`. Expect `YWJj` and `text/plain`. | Pass. A deliberately wrong attachment blob was detected. |
| ISSUE-09 | Scope each replay to one case. Compare Clarity timestamps and PM2.5 raw/value rows by device and frequency, and PurpleAir history rows by sensor and frequency. Check completion and incomplete log outcomes. | Both replays pass. The PurpleAir check detected a single changed archived measurement. |
| ISSUE-11 | Require `2025-01-15T07:00:00-05:00` when formatting `2025-01-15T12:00:00Z` in New York. | Fails with `12:00:00-05:00`. Production ISSUE-01. |
| ISSUE-12 | Assert the exclusive Clarity end in the outgoing POST for both frequencies, exact late-month CSV filenames, and a handled no-match reference result. | Five assertions fail. Production ISSUE-02, ISSUE-03 and ISSUE-04. |

## Production decisions

- ISSUE-01, ISSUE-02 and ISSUE-04 have independently specified corrections. Preserve the timestamp instant, calculate filename dates from the previous calendar month, and send the next UTC month start as the exclusive Clarity endpoint. A Clarity request change will require aligning the recorded POST replay with the correct request contract.
- ISSUE-03 needs a completion policy. For valid sensor readings with no matching tracked reference, decide whether the workflow should save sensor files and warn that references are missing, or keep the month incomplete. The regression checks that the helper handles the no-match result. The precise returned value and completion effect need project authority.

[Production findings](../../test-plan/TESTING_ISSUES.md#production-code-findings) · [Test suite findings](../../test-plan/TESTING_ISSUES.md#current-test-suite-findings) · [Reusable lessons](../../test-plan/TESTING_LESSONS.md)

## Execution evidence

The baseline and final full suite used a temporary copy of tracked package files. The final copy received the working-tree tests. R scripts ran with `--vanilla` and the existing [isolated runner](../F01/run_tests.R).

| Run | Command arguments after `Rscript.exe --vanilla` | Exit and evidence |
| --- | --- | --- |
| Baseline | `verification/F01/run_tests.R <source-copy>` | 0. [Log](baseline.log) |
| Focused | `verification/F01/run_tests.R <source-copy> '^(Helper_(File\|Email\|Time)\|Workflow_Dates\|Download_(Clarity\|PurpleAir\|HelperClarity\|HelperPurpleAir))$'` | 1, six production assertions. [Log](focused.log) |
| Final suite | `verification/F01/run_tests.R <source-copy>` | 1, the same six assertions. [Log](full.log) |
| Configured-key check | Set `CLARITYAPI` and `PURPLEAPI` to `synthetic-configured` in the R child and ran `testthat::test_local(<source-copy>, filter = "^Workflow_Dates$", reporter = "summary", stop_on_failure = TRUE)`. | 0. [Log](configured-keys.log) |
| Mutations | `verification/F01/run_tests.R <mutation-copy> '^(Helper_(File\|Email)\|Download_PurpleAir)$'` | 1, exactly three targeted assertion failures. All three isolated R files were restored and hash-checked. [Log](mutations.log) |

The regressions are active in the ordinary testthat run. The worktree production R files and provider fixtures were preserved. The runs used local mocks and did not exercise live providers or a package build. Existing startup, dependency and plot warnings are retained in the logs.

## Approved download corrections

On 2026-12-12, the user approved UTC timestamp parsing with output-only timezone conversion, the shared calendar bounds for previous-month filenames, and the exclusive Clarity monthly request endpoint. The Clarity request and poll metadata now match the corrected boundary. The measured readings in the replay CSVs came from the existing recorded responses. [Baseline and requirement mapping](../VERIFICATION_REPORT.md#download-suite-baseline) · [Test designs](../TEST_DESIGN.md#download-cases)

Each test run used `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy>` with R 4.4.2 and the library versions listed in the baseline. A focused run adds the indicated filter as the final argument.

| Run | Filter | Result |
| --- | --- | --- |
| New timezone regression before the fix | `^Helper_Time$` | Exit 1. The existing winter formatting assertion failed. The new repeated-hour case detected shifts in both UTC instants and their local displays. [Log](download-time-before.log) |
| Helper and timezone regressions | `^(Helper_Time\|Download_Helper(Clarity\|PurpleAir)\|Report_Timezone\|PurpleAir_IDRange)$` | Exit 0. The winter display, both fallback instants, and all three leap-February filenames passed. [Log](download-helpers-after.log) |
| Download workflow regressions | `^(Download_(Clarity\|PurpleAir\|PurpleAir_Failures)\|Clarity_HistoricalReport\|Workflow_Dates)$` | Exit 0. Both Clarity request frequencies used the exclusive endpoint. The recorded Clarity replay and PurpleAir regressions passed. [Log](download-regressions-after.log) |
| Full suite after the approved corrections | All | Exit 0 with existing warnings. [Log](download-approved-fixes-full.log) |

Regenerated the two time helper pages with `roxygen2::roxygenize(<isolated-source-copy>, roclets = "rd")`. Both passed `tools::checkRd(encoding = "UTF-8")`. [Help check](download-time-help.log)

## PurpleAir status coverage pause

`Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy> '^(Download_HelperPurpleAir|Download_PurpleAir)$'` exited 1 on UT-007a. The filename regression and the recorded PurpleAir download replay passed. The Black-box case reached the production query builder, where `httr2` rejected the vector of IDs before the mock could return the hand-authored JSON. A separate offline probe reproduced the failure for numeric and character vectors and verified the expected readings after supplying a prejoined query value. [Focused run](download-status-focused.log) · [Probe](download-status-query-probe.log) · [Finding](../FINDINGS.md#issue-13-purpleair-status-query-rejects-multiple-ids)

## Status correction and further download helper coverage

The user approved the ISSUE-13 correction. The status helper now uses httr2's comma serialization for the query. The Black-box status case and White-box wire-format case passed, including the prejoined input used by the instant report. A temporary dropped-ID mutation caused only the wire-format assertion to fail. [Mutation report](../MUTATION_REPORT.md#purpleair-status-query)

The focused runs used `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy> <filter>` on R 4.4.2.

| Filter | Result |
| --- | --- |
| `^(Download_HelperPurpleAir\|Download_PurpleAir\|Download_PurpleAir_Failures\|Report_Timezone)$` | Exit 0 after the status fix. [Log](download-status-after.log) |
| `^(Download_HelperPurpleAir\|Download_PurpleAir)$` | Exit 0 with the new history assertions. The initial test assumed chronological row order. Matching observations by UTC timestamp verifies the required association in either order. [Log](download-history-helper-after.log) |
| `^(Download_HelperClarity\|Clarity_HistoricalReport\|Download_Clarity)$` | Exit 0 with the new single-datasource POST test. [Log](download-clarity-post.log) |

Coverage work paused at the open REQ-UT-018 policy for direct Clarity reference writes without an identifier. The probe used `Rscript.exe --vanilla <reference-id-probe.R> <isolated-source-copy>` and fixed February 2024 archive dates. [Probe log](download-reference-id-probe.log) · [Decision needed](../FINDINGS.md#clarity-reference-filename-without-a-datasource-id)

## Clarity reference writer with NULL data

The user approved a clear error for `NULL`. White-box UT-006b verifies that the error explains which data to supply and that the output directory remains empty. `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy> '^Download_HelperClarity$'` exited 1 against the original writer with the `slice()` error. After the fix, the same runner with `^(Download_HelperClarity|Download_Clarity|Clarity_HistoricalReport|Records_Folder)$` exited 0 with existing dependency warnings. The regenerated help page passed `tools::checkRd(encoding = "UTF-8")`. [Before](download-reference-null-before.log) · [After](download-reference-null-after.log) · [Help check](download-reference-null-help.log)

## Clarity download validation

The user approved rejecting empty returns and any missing `datasourceId`. The historical CSV retrieval and reference writer share the validation. The historical report success fixtures now include a valid datasource ID. IT-005a replays a header-only CSV and a later row with a missing ID through the monthly downloader, including the real CSV parser. Both variants fail before archive CSV creation and preserve the prior completion-log bytes.

The following runs used `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy>` on R 4.4.2. The focused filters below were supplied as the final argument.

| Filter | Result |
| --- | --- |
| `^(Download_HelperClarity\|Clarity_HistoricalReport)$` before the fix | Exit 1. UT-005b and UT-006c exposed acceptance of invalid data and a low-level missing-column error. [Log](download-reference-validation-before.log) |
| `^(Download_HelperClarity\|Clarity_HistoricalReport\|Download_Clarity\|Records_Folder)$` after the fix | Exit 0. The empty, missing-column, `NA`, and blank-ID cases passed. [Log](download-reference-validation-after.log) |
| `^(Download_Clarity\|Clarity_HistoricalReport)$` | Exit 0 with the new monthly replay. [Log](download-reference-validation-integration.log) |
| `^(Download_PurpleAir\|Download_PurpleAir_Failures)$` | Exit 0. IT-004b checked both frequencies, UTC endpoints, filename dates, and successful completion for March 2 and 31. [Log](download-purpleair-calendar.log) |
| All | Exit 0 with existing warnings. [Full run](download-final-full.log) |

The three regenerated Clarity help topics passed `tools::checkRd()` with UTF-8 encoding. The new tests rejected an isolated mutation that only checked the first datasource ID in a report. [Help check](download-reference-validation-help.log) · [Mutation report](../MUTATION_REPORT.md#clarity-datasource-validation)

## Partial Clarity download and QA/QC inputs

The user confirmed that a valid partial report completes and that missing and abnormal measurements are preserved for QA/QC. IT-005b uses the real downloader and archive reader to check missing PM2.5 and negative NO₂, the absent tracked sensor's error file, the single completion entry, and the guard against repeating that monthly download.

`Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy> '^(Download_Clarity|Clarity_HistoricalReport|Download_HelperClarity|Helper_File)$'` exited 0. The full suite with the final download cases also exited 0 with existing warnings. An isolated mutation that clamped negative NO₂ caused exactly the expected archive-value assertion to fail. [Focused run](download-clarity-partial-focused.log) · [Full suite](download-clarity-partial-full.log) · [Mutation log](download-clarity-partial-mutation.log)
