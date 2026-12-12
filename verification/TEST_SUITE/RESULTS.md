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
