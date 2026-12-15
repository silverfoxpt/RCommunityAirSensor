# Mutation testing status

Initial step-1 status: no mutation testing was performed during repository investigation. The user subsequently approved F-01 through F-03 and F-04A records-folder corrections. Targeted experiments are recorded below; this is not a project-wide mutation score.

## Monthly analysis report output

Each mutation ran against a separate scratch source copy. The expected cases detected each defect through assertions. The original source hashes matched after the runs.

| Mutation | Change | Detecting cases |
| --- | --- | --- |
| M-AR-001 | Restore the colour label on a boxplot that maps series to fill. | TC-F13-004 and TC-F13-009 flagged the message in both templates and the missing fill title. |
| M-AR-002 | Write the reports directly into `Analysis-Report` by dropping the selected month. | TC-F13-013 flagged the output paths at the timezone boundary. |
| M-AR-003 | Create the analysis folder even when setup receives a negative answer. | TC-AR-001 flagged the unexpected directory. |
| M-AR-004 | Leave backslashes in the Windows knitr figure path. | TC-F18-003 flagged the unchanged path. |

## Monthly Qualtrics Survey mutations

Run each mutation in its own temporary source tree with the offline runner on R 4.4.2. Each R run exited 1 at its expected assertion. SHA-256 values confirmed restoration of the scratch sources and preservation of the worktree sources.

| Mutation | Change and detecting case | Evidence |
| --- | --- | --- |
| M-MQ-U01 | Force answer replacement in `custom_configure_matrix_question_qualtrics()`. MQ-U03 detected altered answer IDs and order when answer replacement was disabled. | [Matrix log](TEST_SUITE/monthly-qualtrics-mutation-matrix-answers.log) |
| M-MQ-U02 | Select the oldest response pointer in `get_qualtrics_report_files()`. MQ-U04 had both files available and detected selection of `apr-old.csv` instead of the latest response pointer. | [Response pointer log](TEST_SUITE/monthly-qualtrics-mutation-stale-response.log) |
| M-MQ-U03 | Treat plain `Cable loose` as an abnormal PurpleAir health answer in `concentrate_unresolved_monitor_qualtrics()`. MQ-U06 detected the false follow-up row for device `1234`. | [Answer marker log](TEST_SUITE/monthly-qualtrics-mutation-unstarred-answer.log) |

Planned integration mutations cover distribution host propagation (MQ-I04), latest-response selection (MQ-I06), unresolved-row preservation (MQ-I10), and premature send logging (MQ-I12). [Procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#case-selection-and-execution-evidence)

### MQ-F01 One-analyst input validation

Each mutation raised the limit from one to two in a separate run of `^Qualtrics_Helper_Secondary$` with the offline runner. R exited 1 on the expected missing-error assertion for each change. The scratch helper was restored after each run and its SHA-256 matched the working source before and after both runs.

| Mutation | Modified helper | Detecting case |
| --- | --- | --- |
| M-MQ-F01-01 | `get_monthly_analysts()` | MQ-F01-U01 |
| M-MQ-F01-02 | `get_monthly_responses_list()` | MQ-F01-U02 |

### MQ-F02 Publication and retry

Each mutation ran separately in a scratch source copy with `^Qualtrics_Monthly_CreateSurvey$` and exited 1 at its intended assertions in MQ-F02-U01. The restored scratch source and working source matched the pre-mutation SHA-256.

| Mutation | Change | Detected behavior |
| --- | --- | --- |
| M-MQ-F02-01 | Move the `CreateSurvey` write ahead of activation | May was logged despite the activation error |
| M-MQ-F02-02 | Accept the returned ID without checking `published` | An unpublished May response completed creation |
| M-MQ-F02-03 | Bypass the pending file | Retry exported and imported the template again |

### MQ-F03 Question host routing

Each mutation ran in the disposable source tree with the matching unit-file filter and exited 1 on the expected host comparison. Source hashes matched before the mutations and after restoration.

| Mutation | Change | Detecting case |
| --- | --- | --- |
| M-MQ-F03-01 | Restore the IAD default on question PUT | MQ-F03-U01 |
| M-MQ-F03-02 | Hardcode USF on the shared matrix PUT | MQ-F03-U02 |
| M-MQ-F03-03 | Hardcode USF on the unresolved-question PUT | MQ-F03-U03 |
| M-MQ-F03-04 | Drop the monthly entry point's override on both unresolved-question updates | MQ-F03-U04 |

### MQ-F07 Template update prerequisite

Three isolated runs of `^Qualtrics_Monthly_CreateSurvey$` each exited 1 at the MQ-F07-U01 checks. The scratch file was restored after each run and matched the original working SHA-256.

| Mutation | Change | Detected behavior |
| --- | --- | --- |
| M-MQ-F07-01 | Accept any monthly update date | A stale log permitted import and completion |
| M-MQ-F07-02 | Require exactly one qualifying update | The fixture with two valid May updates raised an error |
| M-MQ-F07-03 | Treat all update actions as monthly updates | A May weekly entry satisfied the monthly gate |

### MQ-F08 Empty export guard

Two isolated runs with `^Qualtrics_Monthly_RetrieveSurvey$` exited 1 in MQ-F08-U01. After restoration, the scratch and working source matched the original SHA-256.

| Mutation | Change | Detected behavior |
| --- | --- | --- |
| M-MQ-F08-01 | Bypass the empty export check | Both saved CSV hashes changed and the logger received both retrieval actions during the empty fetch |
| M-MQ-F08-02 | Reject one row as well as zero rows | The valid one-row retry raised an error |

## F-01: canonical-heading sensitivity

Requirement: REQ-F01-001. Source/test baseline: `5a68792acb9af319679542cc443aa478f2139d5b` plus the approved F-01 correction and new canonical-header regressions. Tests use the user-approved headings and hand-specified expected associations.

All mutations were performed separately in an isolated temporary package copy. Before each mutation, fixed source files were copied from the workspace. In `finally`, fixed copies were restored. Workspace source hashes before/after the experiment were identical, and restored copy hashes matched the workspace.

| Mutation | File / symbol / wrong heading | Expected detecting test | Actual detecting test | Outcome |
| --- | --- | --- | --- | --- |
| M-F01-001 | `R/Helper_File.R:129`, Qualtrics metadata branch: `Data sharing setting` | TC-F01-001 | TC-F01-001 | Detected; R exit 1, missing-column reader error |
| M-F01-002 | `R/Qualtrics_Helper_Secondary.R:71`, personnel: `Host contact person` | TC-F01-003 | TC-F01-003 | Detected; R exit 1, missing-column reader error |
| M-F01-003 | Same file/line, personnel: `Short code` | TC-F01-003 | TC-F01-003 | Detected; R exit 1, missing-column reader error |
| M-F01-004 | Same file `:518`, monitor sites: `Location short code` | TC-F01-002 | TC-F01-002 | Detected; R exit 1, missing-column reader error |
| M-F01-005 | Same file `:524`, monitor sites: `Data sharing setting` | TC-F01-002 | TC-F01-002 | Detected; R exit 1, missing-column reader error |

No survivor or behaviorally equivalent mutation was observed in these five targeted experiments. No test improvement was required for these heading reversions. This does not establish sensitivity to other scientific, state-management, or interface defects.

Evidence: [F01/MUTATIONS.csv](F01/MUTATIONS.csv), individual logs under `F01/`, and [F01/RESOLUTION.md](F01/RESOLUTION.md). Unmutated canonical regressions passed before the mutation experiments. Restored source then built successfully; no production mutation remains in the shared workspace.

## F-02: accumulation-preservation sensitivity

Requirement REQ-F02-001. Baseline `923b0f70f57385a9c7757b0becafd0ae2bf08dae` plus approved F-02 fix/tests. Mutants were introduced separately only in a temporary source copy; each run used the F-02 test file. Shared fixed-source hashes stayed unchanged and isolated source was restored in `finally`, with matching hashes in [F02/RESTORATION_HASHES.txt](F02/RESTORATION_HASHES.txt).

| Mutation | Function / introduced defect | Expected detecting tests | Actual detecting tests | Outcome |
| --- | --- | --- | --- | --- |
| M-F02-001 | `add_unresolved_rows`, line 427: replace `return(unresolvedList)` with original `return()` | TC-F02-001/002/003/005 | TC-F02-001/002/003/005 | Detected by assertion failures, R exit 1 |
| M-F02-002 | Same helper, line 437: return only new_rows instead of appending them to accumulated rows | TC-F02-003/004 | TC-F02-003/004 | Detected by assertion failures, R exit 1 |

No mutant survived and neither is equivalent under the approved contract. Failures were table/NULL or missing-row mismatches, not runtime infrastructure or compilation errors. The all-six positive control detects the second mutation while intentionally passing against the original empty-return implementation. No further test improvement was needed for these two mutations; untested policies remain outside this claim.

Exact mutated statements, line anchors, expected/actual tests and raw logs: [F02/MUTATIONS.csv](F02/MUTATIONS.csv), [M-F02-001.log](F02/M-F02-001.log), [M-F02-002.log](F02/M-F02-002.log). Restored isolated source subsequently built successfully. Only the approved one-line correction remains in shared production code.

## F-03: incomplete-download and console sensitivity

Requirement REQ-F03-001. Baseline `3a0a2a53fbd85b16967c54346440fc24315bd69f` plus approved changes. Four mutants were applied separately only in an isolated temporary package copy. Shared fixed source was unchanged; finally restored the copy and matching hashes were recorded before its successful build.

| Mutation | Introduced defect in save_purpleAir_to_csv | Expected tests | Actual tests | Outcome |
| --- | --- | --- | --- | --- |
| M-F03-001 | Bypass incomplete-month gate | TC-F03-001/002/003/004 | TC-F03-001/002/003/004 | Detected by assertion failures, R exit 1 |
| M-F03-002 | Discard daily failure IDs | TC-F03-001/003/004 | TC-F03-001/003/004 | Detected by assertion failures, R exit 1 |
| M-F03-003 | Discard hourly failure IDs | TC-F03-002/003 | TC-F03-002/003 | Detected by assertion failures, R exit 1 |
| M-F03-004 | Replace message with paste0: gate still works but error is not printed | TC-F03-001/002/003/004 | TC-F03-001/002/003/004 | Detected by missing-console assertions, R exit 1 |

No survivor/equivalent mutation was observed in this set. These were behavioral assertions rather than namespace, compilation or infrastructure failures. The separate original-source F-03-A invalid-nrow errors are not counted as mutation kills. Details: [F03/MUTATIONS.csv](F03/MUTATIONS.csv), individual logs and [F03/RESTORATION_HASHES.txt](F03/RESTORATION_HASHES.txt). No additional test change was needed after these experiments; full scientific/project mutation coverage is not claimed.

## F-04A: selected records-folder routing

Requirement REQ-F04-001. Original source baseline dcc6e167de084e291c2ec392bc58cb00ceb3cf01; experiments use the approved records fix/new tests in an isolated temporary copy. Each mutation starts from restored fixed sources; finally restores all seven R files. Shared-source hashes stayed unchanged and restored hashes match [F04/RESTORATION_HASHES.csv](F04/RESTORATION_HASHES.csv).

| Mutation | Introduced routing/state defect | Required detecting core test | Outcome |
| --- | --- | --- | --- |
| M-F04-001 | Monitor workbook path reads environment instead of argument | TC-F04-001 | Detected by behavioral assertions |
| M-F04-002 | Reference workbook path reads environment instead of argument | TC-F04-002 | Detected by behavioral assertions |
| M-F04-003 | Shortcode helper drops folder when calling reference reader | TC-F04-002 | Detected by behavioral assertions |
| M-F04-004 | Clarity reference splitter drops folder | TC-F04-003 | Detected by behavioral assertions |
| M-F04-005 | Clarity download drops folder at reference-split boundary | TC-F04-008 | Detected by behavioral assertions |
| M-F04-006 | Analysis renderer replaces explicit folder with environment value | TC-F04-006 | Detected by behavioral assertions |
| M-F04-007 | Clarity report reintroduces global environment mutation | TC-F04-007 | Detected by inside-read/after-read environment assertions |
| M-F04-008 | PurpleAir download drops validated metadata folder | TC-F04-004 | Detected by behavioral assertions |

All eight mutants exit 1 with expected core-test assertions; no survivor/equivalent mutant observed. Exact lines/statements and all **reported** detecting cases are in [F04/MUTATIONS.csv](F04/MUTATIONS.csv); reporting may stop at testthat's default ten-failure limit, so no exhaustive detecting-test set is inferred from a capped log. These are mismatched metadata/state assertions rather than compilation or infrastructure failures. No test change was required after mutation experiments. Late report reads/PDFs and F-04B upload/Qualtrics paths were not mutated or executed; they are outside this sensitivity claim. Restored isolated source subsequently built successfully.

## F-16 setup sensitivity

No new production mutation was introduced for the eight-line test-setup deletion. The before/after full-suite experiment provides direct sensitivity evidence: the original unused private reads produce two file-level setup errors with the ignored DCF absent; deleting them lets the unchanged fixture assertions execute and the suite pass. [F16/baseline-suite.log](F16/baseline-suite.log) and [F16/after-suite.log](F16/after-suite.log) retain the results. These are configuration failures in the baseline, not behavioral mutation kills or a scientific mutation score.

## F-05 Celsius screening and display sensitivity

Four isolated defects were introduced individually and restored byte-for-byte by [F05/run_mutations.R](F05/run_mutations.R). All four exit 1 through expected behavioral assertions; no survivor/equivalent mutant was observed in this set.

| Mutation | Defect | Actual detecting cases |
| --- | --- | --- |
| M-F05-001 | Restore numeric cutoff 140 | TC-F05-001 |
| M-F05-002 | Change strict > to >= | TC-F05-001; TC-F05-002; TC-F05-003 |
| M-F05-003 | Restore Fahrenheit graph label | TC-F05-004 |
| M-F05-004 | Restore temperature limits 0 to 135 | TC-F05-004 |

[F05/MUTATIONS.csv](F05/MUTATIONS.csv) records exact statements and per-mutant logs. These are assertion failures, not setup/compilation failures; no reporting cap was reached. [F05/RESTORATION_HASHES.csv](F05/RESTORATION_HASHES.csv) confirms corrected shared helper/template hashes match restored copies; the subsequent full suite passes. No shared-source mutation or scientific mutation score is claimed. Full PDF generation, other plot ranges and separate provider unit contracts were not mutated.

## F-06 Clarity humidity screening

| Mutation | Temporary defect | Detecting cases |
| --- | --- | --- |
| M-F06-001 | Flag readings equal to the threshold as well as those above it | TC-F06-001, TC-F06-002 and TC-F06-003 |
| M-F06-002 | Use 101 for all recognized humidity fields even when an override is supplied | TC-F06-002 |

Both mutations triggered the expected assertion failures in an isolated source copy. The driver restored the helper byte for byte after each mutation. The final source hashes match the workspace and the full suite passed after restoration. [Driver](F06/run_mutations.R), [run log](F06/mutation-run.log) and [hashes](F06/FINAL_FILE_HASHES.csv).

## F-07 Clarity historical report diagnostics

| Mutation | Temporary defect | Detecting cases |
| --- | --- | --- |
| M-F07-001 | Suppress the warning for exactly two URLs | TC-F07-002 |
| M-F07-002 | Return NULL when the polling budget is exhausted | TC-F07-004 |
| M-F07-003 | Omit the provider's failure reason | TC-F07-003 and TC-F07-007 |

All three mutants were detected by targeted test expectations. The third mutation surfaces as a test error because `expect_error()` rethrows errors whose text fails to match the expected reason. The driver restored the helper after each mutation, and the restored source matches the tested workspace hash. [Driver](F07/run_mutations.R), [run log](F07/mutation-run.log) and [hashes](F07/FINAL_FILE_HASHES.csv).

## F-08 Qualtrics routing

| Mutation | Temporary defect | Detecting cases |
| --- | --- | --- |
| M-F08-001 | Restore the hardcoded USF distribution URL | TC-F08-001, TC-F08-003, TC-F08-004, TC-F08-005 |
| M-F08-002 | Use the default host to create the mailing list | TC-F08-002, TC-F08-003, TC-F08-004, TC-F08-005 |
| M-F08-003 | Use the default host to add contacts | TC-F08-002, TC-F08-003, TC-F08-004, TC-F08-005 |
| M-F08-004 | Restore column indexing in the reminder log lookup | TC-F08-005 |

All four mutations were detected with the HTTP boundary mocked. The driver restored the source after each run, and the full suite passed afterward. [Driver](F08/run_mutations.R), [run log](F08/mutation-run.log) and [hashes](F08/FINAL_FILE_HASHES.csv).

## F-09 Setup configuration

| Mutation | Temporary defect | Detecting cases |
| --- | --- | --- |
| M-F09-001 | Apply replacements even when the user declines | TC-F09-001 |
| M-F09-002 | Drop the sender address from the settings to save | TC-F09-001 and TC-F09-004 |
| M-F09-003 | Offer generated defaults for already configured keys | TC-F09-003 |
| M-F09-004 | Omit the check for edits during setup | TC-F09-006 |

All four mutations were detected. The driver restored the original source after each attempt, and the full suite ran against the restored copy. [Driver](F09/run_mutations.R), [run log](F09/mutation-run.log) and [hashes](F09/FINAL_FILE_HASHES.csv).

## F-10 Completeness table colors

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F10-001 | Exclude exactly 25% missing from yellow in Clarity | TC-F10-001 |
| M-F10-002 | Exclude exactly 25% missing from yellow in PurpleAir | TC-F10-002 |
| M-F10-003 | Allow another issue after a Clarity missing-timestamp summary to receive yellow | TC-F10-003 |
| M-F10-004 | Allow another issue after a PurpleAir missing-timestamp summary to receive yellow | TC-F10-004 |

The tests detected all four temporary defects. The driver restored each modified template byte for byte. The full suite passed after restoration. [Driver](F10/run_mutations.R), [run log](F10/mutation-run.log) and [hashes](F10/FINAL_FILE_HASHES.csv).

## F-12 Averaging-period labels

| Mutation | Temporary defect | Detecting cases |
| --- | --- | --- |
| M-F12-001 | Restore the hourly label for the PM2.5 line | TC-F12-001 through TC-F12-004 |
| M-F12-002 | Remove the PM2.5 reference note | TC-F12-001 through TC-F12-004 |
| M-F12-003 | Move the PM2.5 reference line to 36 | TC-F12-001 through TC-F12-004 |
| M-F12-004 | Restore the daily label on the raw NO2 table call | TC-F12-005 |
| M-F12-005 | Restore the daily label on the calibrated NO2 table call | TC-F12-005 |

All five mutations were detected. The driver restored each file byte for byte, and the full suite passed after restoration. [Driver](F12/run_mutations.R), [run log](F12/mutation-run.log) and [hashes](F12/FINAL_FILE_HASHES.csv).

## F-13 Descriptive-table cutoff warning

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F13-001 | Warn for readings equal to 500 | TC-F13-003 |
| M-F13-002 | Lose the input timestamps when collecting readings | TC-F13-002 |
| M-F13-003 | Omit the detail list beneath a full-width figure | TC-F13-004 |

The isolated driver restored the original helper bytes after each mutation. [Driver](F13/run_mutations.R) and [run log](F13/mutation-run.log).

## F-13 Analytical plot range

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F13-004 | Apply the 60 cutoff before calculating boxplot statistics | TC-F13-007 |
| M-F13-005 | Treat a reading of exactly 60 as outside the display range | TC-F13-007 |
| M-F13-006 | Omit the timestamped readings between the two thresholds | TC-F13-004 |
| M-F13-007 | Report the reading at 500 in the higher-threshold note | TC-F13-003 |

The run used a temporary copy and restored the original helper bytes after each mutation. [Driver](F13/run_mutations.R) and [run log](F13/plot-range-mutations.log).

## F-13 Configurable report timezone

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F13-008 | Group by UTC hour after conversion to the selected timezone | TC-F13-010 |
| M-F13-009 | Drop the timezone before calling the report templates | TC-F13-013 |
| M-F13-010 | Construct the PurpleAir instant query from UTC calendar month boundaries | TC-F13-016 |

The isolated source copy was restored byte for byte. [Driver](F13/run_mutations.R) and [run log](F13/timezone-mutations.log).

## F-13 Calibrated-only reference monitors

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F13-011 | Leave placeholder rows in the raw series for reference monitors | TC-F13-017 |
| M-F13-012 | Request the raw field for individual NO2 reference trends | TC-F13-019 |
| M-F13-013 | Apply legend labels by position instead of series name | TC-F13-017 |

The isolated source copy was restored byte for byte. [Driver](F13/run_mutations.R) and [run log](F13/reference-mutations.log).

## F-14 Archived completeness

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F14-001 | Count repeated rows multiple times | TC-F14-001 |
| M-F14-002 | Include timestamps at or after the exclusive end | TC-F14-002 |
| M-F14-003 | Admit timestamps off the UTC hourly grid | TC-F14-002 |
| M-F14-004 | Cover an hour even when all values for the field are missing | TC-F14-003 |

All four mutations were detected and the isolated helper was restored byte for byte. [Driver](F14/run_archive_mutations.R) and [run log](F14/archive-mutations.log).

## F-15 PurpleAir ID range

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F15-001 | Allow IDs with at least five digits in the workbook | TC-F15-001 |
| M-F15-002 | Accept only six digits in the archives | TC-F15-002 |
| M-F15-003 | Match IDs by prefix in the instant report | TC-F15-003 |

All three mutations were detected and the source copy was restored byte for byte. [Driver](F15/run_id_mutations.R) and [run log](F15/id-range-mutations.log).

## F-18 Template overrides

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F18-001 | Reject matching files from the configured template folder | TC-F18-001 |

The override assertion detected the change, and the scratch source was restored byte for byte. [Run log](F18/template-mutation.log).

## F-19 SMTP2GO recipient arrays

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F19-001 | Skip normalization for the supplied recipients | TC-F19-001 |

The JSON assertions detected the change, and the scratch source was restored byte for byte. [Run log](F19/recipient-mutation.log).

## F-19 SMTP2GO processing failures

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F19-002 | Check failure details alone and ignore a positive failed count | TC-F19-002 |
| M-F19-003 | Check the failed count alone and ignore failure details | TC-F19-002 |

The regression detected both mutations. The scratch source was restored byte for byte. [Count mutation](F19/M-F19-002.log) and [details mutation](F19/M-F19-003.log).

## F-20 Confirmed email submission

| Mutation | Temporary defect | Detecting case |
| --- | --- | --- |
| M-F20-001 | Accept an SMTP2GO response with a zero success count | TC-F20-002 |

The regression detected the erroneous acceptance and the resulting log writes. The scratch source was restored byte for byte. [Run log](F20/send-log-mutation.log).

| Mutation | Temporary change | Detection |
| --- | --- | --- |
| M-F20-002 | Use today's workbook for an archived monthly Qualtrics report | TC-F20-004 failed when it looked for the current month's workbook. The fixture contains the April snapshot. |

The isolated mutation was detected, and the restored source matched the production file's SHA-256 hash. [Run log](F20/date-mutation.log).

## Workbook rows, upload roots, and hourly gaps

| Mutation | Temporary change | Detecting case |
| --- | --- | --- |
| M-F20-003 | Restore the row 100 cap in the shared workbook reader | TC-F20-009 |
| M-F20-004 | Restore the 1,000-row type-inference limit for tracking sheets | TC-F20-010 |
| M-F04-009 | Read the weekly template snapshot from the environment root while logging to the explicit upload root | TC-F04-010 |
| M-F14-005 | Ignore the elapsed gap when grouping equal readings | TC-F14-006 and TC-F14-007 |

All four mutations were detected. Each scratch file was restored to the production file's SHA-256 hash. [Run log](review-fixes-mutations.log).

## Test suite assertion fixes

| Mutation | Temporary change | Detecting case |
| --- | --- | --- |
| M-TS-006 | Repeat the first shortcode in place of a distinct second code. | ISSUE-06 |
| M-TS-008 | Replace the encoded attachment bytes with `eHl6`. | ISSUE-08 |
| M-TS-009 | Increase the first hourly `pm2.5_alt` value for sensor `101281` by one before writing. | TC-F03-006 replay |

Each mutation caused its intended assertion to fail. The run reported three failures, and SHA-256 checks confirmed restoration of all three scratch files. [Mutation evidence](TEST_SUITE/mutations.log)

## PurpleAir status query

M-DL-013 temporarily sent only the first element of `sensor_ids` as `show_only` in `R/Download_HelperPurpleAir.R:get_multi_sensors_status`. The isolated run used `Rscript.exe --vanilla verification/F01/run_tests.R <mutation-copy> '^Download_HelperPurpleAir$'`. Exit 1 contained one UT-007b assertion failure, as expected. The test received two truncated queries for vector inputs and a full query for the prejoined input. SHA-256 checks confirmed that the copy was restored and the approved workspace source stayed intact. [Mutation run](TEST_SUITE/download-status-mutation.log)

## Clarity datasource validation

M-DL-014 temporarily limited missing-ID checks to the first row in `R/Download_HelperClarity.R:validate_clarity_data`. `Rscript.exe --vanilla verification/F01/run_tests.R <mutation-copy> '^(Download_HelperClarity|Clarity_HistoricalReport)$'` exited 1. UT-005b and UT-006c detected acceptance of invalid later rows. The reference writer also created an archive file under the mutation, which failed the empty-directory assertion. SHA-256 checks confirmed restoration and matched the workspace source. [Mutation log](TEST_SUITE/download-reference-validation-mutation.log)

## Clarity measurement preservation

M-DL-015 temporarily clamped negative NO₂ to zero in `R/Download_HelperClarity.R:clarity_download_report_csv`. The isolated run used `Rscript.exe --vanilla verification/F01/run_tests.R <mutation-copy> '^Download_Clarity$'` and exited 1 at the expected IT-005b assertion. The archive returned `0` in place of `-2.5`. SHA-256 checks confirmed restoration and matched the workspace source. [Mutation log](TEST_SUITE/download-clarity-partial-mutation.log)

## Monthly download confirmation

M-F03-005 and M-F03-006 reversed the interactive answer check in `save_purpleAir_to_csv()` and `save_clarity_to_csv()` in a disposable package copy. The combined run `Rscript.exe --vanilla verification/F01/run_tests.R <mutation-copy> '^Download_(Clarity|PurpleAir_Failures)$'` exited 1. TC-F03-001 and TC-F03-003 detected PurpleAir exports and a log entry after `N`. TC-F03-007 detected Clarity writes after `N` and missing CSVs after `Y`. SHA-256 checks matched both restored copy files to the working source. [Verification results](TEST_SUITE/RESULTS.md#confirmation-for-incomplete-downloads)

## Monthly download automation modes

M-F03-007 made `accept_partial_download()` return true for `AUTO_REJECT` in a disposable package copy. `Rscript.exe --vanilla verification/F01/run_tests.R <mutation-copy> '^Download_Mode$'` exited 1. TC-DL-MODE-001 and TC-DL-MODE-002 detected unexpected archive CSVs and completion entries after rejection. The restored copy matched the working source by SHA-256. [Verification results](TEST_SUITE/RESULTS.md#monthly-download-automation-modes)
