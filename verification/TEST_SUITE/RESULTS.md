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

## Monthly Qualtrics Survey unit run

Executed against a disposable copy of the worktree at `f5980bc` on Windows with R 4.4.2, testthat 3.2.3, httr2 1.1.2, withr 3.0.2, mockery 0.4.5, readxl 1.4.3, openxlsx 4.2.8, qualtRics 3.2.0 and covr 3.6.4. The runner clears provider credentials and operational roots. The unit cases use synthetic API replies and temporary files. The host and workbook helper regressions were extracted unchanged into case-only files in the disposable tree because their normal files also contain integration cases.

| Run | Command or scope | Result |
| --- | --- | --- |
| Baseline | `Rscript --vanilla verification/F01/run_tests.R <copy> '^(Helper_Email\|Qualtrics_(WorkbookHeaders\|UnresolvedMonitor)\|MonthlyQualtrics_ExistingUnit_(Host\|Workbook))$'` | 18 existing cases, exit 0. The first attempt stopped at a BOM in a generated scratch test file. Recreating it as UTF-8 without a BOM resolved the setup error. [Baseline](monthly-qualtrics-unit-baseline.log) · [First attempt](monthly-qualtrics-unit-baseline-setup.log) |
| Request and logic | Same runner with `^(Qualtrics_Helper_(Main\|LogicAndFlow)\|MonthlyQualtrics_ExistingUnit_Host)$` | MQ-U01 through MQ-U03 and related host regressions passed. [Focused run](monthly-qualtrics-unit-request-logic.log) |
| State, snapshot and email | Same runner with `^(Helper_Email\|Qualtrics_(Helper_Secondary\|Monthly_UpdateTemplateSurvey\|UnresolvedMonitor\|WorkbookHeaders)\|MonthlyQualtrics_ExistingUnit_Workbook)$` | MQ-U04 through MQ-U08 and related regressions passed. [Focused run](monthly-qualtrics-unit-state-email.log) |
| Combined units | Same runner with `^(Helper_Email\|Qualtrics_(Helper_(Main\|LogicAndFlow\|Secondary)\|Monthly_UpdateTemplateSurvey\|UnresolvedMonitor\|WorkbookHeaders)\|MonthlyQualtrics_ExistingUnit_(Host\|Workbook))$` | 34 cases, exit 0. [Combined run](monthly-qualtrics-unit-full.log) |
| Build | `R CMD build --no-build-vignettes --no-manual <copy>` | Source package built, exit 0. [Build log](monthly-qualtrics-unit-build.log) |
| Installed-package line coverage | `covr::package_coverage(<unit-only-copy>, type = "tests", quiet = TRUE)` and `covr::tally_coverage(..., by = "line")` | Exit 0. Helper Main 78/257, Logic and Flow 35/132, Secondary 144/205, Monthly Template Update 38/63 and Helper Email 52/52. [Coverage log](monthly-qualtrics-unit-coverage.log) |

The runs reported existing Windows locale warnings and the testthat build-version notice. The full mixed suite remains pending review of the integration cases. At the time of the unit run, the snapshot help differed from the observed return. The later help correction is recorded in MQ-F05. [Snapshot help check](#mq-f05-snapshot-helper-help)

## Monthly Qualtrics template integration

MQ-I01 passed all 20 assertions on Windows with R 4.4.2. In a disposable worktree copy, stage the case and its two existing workbook setup helpers from `test-Qualtrics_WorkflowFiles.R`. Run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I01$'`. Exit status was 0. The runtime emitted the same locale and testthat build-version notices as the unit run. [MQ-I01 test](../../tests/testthat/test-Qualtrics_WorkflowFiles.R) · [Run log](monthly-qualtrics-mq-i01.log)

The mock supplied three question definitions under `result` and three metadata-only update replies. The real workflow copied the records workbook to the dated snapshot and updated one monitor question and two unresolved-issue questions. The request and file assertions checked the dummy token, outgoing JSON, retained answers and display logic, the selected open issue, preserved decoy files, and a single log entry after all three updates. The off-host response models the provider's documented token proxy behavior. [API evidence](../EXTERNAL_INTERFACES.md#qualtrics-question-replay-for-mq-i01) · [Datacenter finding](../MONTHLY_QUALTRICS/MQ-F03.md)

MQ-I02 passed all six assertions on Windows with R 4.4.2, testthat 3.2.3 and httr2 1.1.2. Stage only MQ-I02 and its two workbook setup helpers from `test-Qualtrics_WorkflowFiles.R` in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I02$'`. Exit status was 0 with the existing locale and testthat build-version notices. [MQ-I02 run log](monthly-qualtrics-mq-i02.log)

The replay accepted the QID1 GET and PUT and the QID66 GET. It returned a Qualtrics-shaped HTTP 503 for the QID66 PUT. The real httr2 handler surfaced `httr2_http_503`, and the captured sequence ended at that PUT. The workbook snapshot was already copied. Import files, logs and decoy files retained their initial hashes, and the update log contained zero completion rows. Recovery after a partial remote update remains unverified. [Qualtrics HTTP response guide](https://developer-docs.qualtrics.com/docs/public-api/instructions/responses/) · [API evidence](../EXTERNAL_INTERFACES.md#qualtrics-question-replay-for-mq-i02)

## Monthly Qualtrics create request contract

The pre-fix diagnostic captured `SurveyEntry` and `SurveyElements` in a JSON POST to `/API/v3/survey-definitions`. The three documented top-level fields were absent. A mock based on the request schema returned HTTP 400, and the workflow propagated the error and preserved both scratch logs. The diagnostic targets the `f5980bc` baseline. [Probe log](monthly-qualtrics-mq-i03-contract-probe.log) · [Create Survey schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/create-survey-request-body/)

The updated QSF helper passed all 41 assertions in `test-Qualtrics_Helper_Main.R` on Windows with R 4.4.2 and httr2 1.1.2. Run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_Helper_Main$'`. The request dry run checked the serialized multipart body, the QSF data types and the token and host. The tests also checked ID extraction and temporary-file cleanup on success and HTTP rejection. The package source build passed. [Unit run](monthly-qualtrics-qsf-import-unit.log) · [Build](monthly-qualtrics-qsf-import-build.log)

MQ-I03 passed all 15 assertions offline on the same runtime. Stage only the MQ-I03 case from `test-Qualtrics_WorkflowFiles.R` as `test-Qualtrics_MQ_I03.R` in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I03$'`. The mock received the exported questions and settings in the renamed QSF and supplied a distinct survey ID for activation and publication. The selected monthly log added exactly one May creation and a repeat made no API calls or log changes. The update and decoy logs retained their initial hashes. The runner exited 0 with the existing locale and dependency-build warnings. Live acceptance of the exported QSF remains **Need reverify**. [MQ-I03 run](monthly-qualtrics-mq-i03.log) · [MQ-F06](../MONTHLY_QUALTRICS/MQ-F06.md)

On 2026-12-13, a fresh offline run using `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_Helper_Main$'` passed all 43 assertions on Windows R 4.4.2, including multipart upload, survey ID extraction, and temporary-file cleanup on success and rejection. It exited 0 with the existing locale warnings and testthat build-version notice. Provider acceptance and preservation of the imported definition are listed under **Live check needed**. [Helper tests](../../tests/testthat/test-Qualtrics_Helper_Main.R) · [Live check needed](../FINDINGS.md#live-check-needed)

## Monthly Qualtrics distribution

MQ-I04 passed all 14 assertions on Windows with R 4.4.2 and httr2 1.1.2. Stage only MQ-I04 from `test-Qualtrics_WorkflowFiles.R` as `test-Qualtrics_MQ_I04.R` in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I04$'`. Exit status was 0 with the existing locale and testthat build-version warnings. [MQ-I04 run](monthly-qualtrics-mq-i04.log)

The three POSTs used the selected datacenter. The contact body used only the selected root's analyst, and the distribution used the new list ID, the May survey ID, the configured message and library, and a Multiple link. The monthly log kept its initial bytes through request submission and gained one `SendSurvey` after the mocked HTTP 200. A repeat made no additional calls or writes. Both rosters and the decoy log retained their initial hashes. Live recipient compatibility remains **Need reverify**. The user confirmed the retrieval schedule sets the deadline. [API evidence](../EXTERNAL_INTERFACES.md#qualtrics-distribution-replay-for-mq-i04) · [MQ-F09](../MONTHLY_QUALTRICS/MQ-F09.md) · [MQ-F10](../MONTHLY_QUALTRICS/MQ-F10.md)

MQ-I05 passed all six assertions on the same runtime. Stage only MQ-I05 from `test-Qualtrics_WorkflowFiles.R` as `test-Qualtrics_MQ_I05.R` in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I05$'`. The mock accepted the mailing list and contact, then returned HTTP 500 to the distribution for the expected May survey and list. httr2 surfaced `httr2_http_500`. The roster and monthly log kept their original bytes, with no `SendSurvey` to suppress a later run. The case ended at rejection and did not attempt a retry. Exit status was 0 with the existing locale and testthat build-version warnings. [MQ-I05 run](monthly-qualtrics-mq-i05.log) · [API evidence](../EXTERNAL_INTERFACES.md#qualtrics-rejection-replay-for-mq-i05)

## Monthly Qualtrics response retrieval

MQ-I06 passed all nine assertions on Windows with R 4.4.2 and qualtRics 3.2.0. Stage `test-Workflow_QualtricsMonthlyResponses.R` containing only the MQ-I06 case in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Workflow_QualtricsMonthlyResponses$'`. Exit status was 0 with the existing locale and testthat build-version warnings. [MQ-I06 run](monthly-qualtrics-mq-i06.log)

The credential mock checked `install = FALSE` and the fetch mock received the selected root's April survey ID. Of the three unsorted submissions for one `RecipientEmail`, the workflow saved only the `11:00` response. The question descriptions matched the column map read by the real extractor. Both April log pointers named the files that were written, and the decoy files retained their initial hashes. The replay starts with available responses. The response-availability gate remains open in MQ-F08. [User decision](../DECISION_LOG.md#monthly-invitation-and-repeat-submissions) · [Client boundary](../EXTERNAL_INTERFACES.md#qualtrics-response-replay-for-mq-i06) · [Response gate finding](../MONTHLY_QUALTRICS/MQ-F08.md)

MQ-I07 passed all six assertions with qualtRics 3.2.0. Extract only MQ-I07 from `test-Workflow_QualtricsMonthlyResponses.R` as `test-Qualtrics_MQ_I07.R` in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I07$'`. The fetch mock raised the missing-progress-ID error for the logged April survey. The workflow passed that error to the caller, created no files, and preserved the two saved CSVs and monthly log byte-for-byte. The case covers a thrown client error. MQ-F08 tracks the behavior when the client returns an empty result as data. Exit status was 0 with the existing locale and testthat build-version warnings. [MQ-I07 run](monthly-qualtrics-mq-i07.log) · [Client boundary](../EXTERNAL_INTERFACES.md#qualtrics-export-failure-replay-for-mq-i07)

## Monthly Qualtrics historical report

MQ-I08 passed all 11 assertions on Windows with R 4.4.2 and qualtRics 3.2.0. Extract only MQ-I08 from `test-Workflow_QualtricsMonthlyResponses.R` as `test-Qualtrics_MQ_I08.R` in a disposable source tree and run `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I08$'`. Exit status was 0. Three warnings about description field counts were recorded alongside the existing startup notices. [MQ-I08 run](monthly-qualtrics-mq-i08.log) · [Parsing finding](../MONTHLY_QUALTRICS/MQ-F11.md)

With the clock set to May, retrieval selected the logged April survey and wrote both April exports. The report used the newly retrieved response rather than the superseded April response. Its April workbook supplied monitor `555901`, and the report data showed the analyst as submitted, the monitor as `Online`, and the March follow-up as resolved with `Reconnected at site`. The renderer captured the inputs and wrote a scratch placeholder at `DataQAReport - 2026-04-01.pdf`. The active tracker and decoy files retained their hashes. The log gained only the two retrieval pointers. SMTP2GO was guarded against calls, and PDF formatting was outside this run. [Historical report decision](../F20/RESOLUTION.md#select-report-and-download-dates) · [MQ-I08 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i08-retrieve-into-a-historical-report)

### MQ-I09 Missing historical question file

On 2026-12-13, MQ-I09 passed all five assertions offline against `e56c54d` plus the new test. A disposable source tree contained the unchanged case as `test-Qualtrics_MQ_I09.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I09$'` exited 0. The four related helper cases passed 14 assertions before and after the edit using the filter `^Qualtrics_Helper_Secondary$`. The full workflow test file passed a syntax check. The log records exact commands, Windows R 4.4.2, dependency versions and existing locale and testthat build notices. [Run log](monthly-qualtrics-mq-i09.log)

The error identified the missing file by its full path under the selected scratch root, ending in `CSV/Qualtrics/Monthly/QuestionDescription_monthOf_2026-04-01.csv`. The matching default-root file was available. Email was requested. Qualtrics credential setup, Qualtrics fetch, httr2 request execution, SMTP2GO submission and rendering each had zero calls. No report directory or new files appeared, and both roots' file hashes, including the monthly log and active unresolved-monitor list, matched their originals. The case produced no new finding. [Test case](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R) · [MQ-I09 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i09-historical-input-missing-before-rendering)

### MQ-I10 Current report carries issues forward

MQ-I10 passed eight assertions offline against `a1f7997` plus the new test on 2026-12-13. The disposable source tree contained the unchanged MQ-I10 block as `test-Qualtrics_MQ_I10.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I10$'` exited 0. The related helper tests passed 26 assertions before and after the edit using `^Qualtrics_(Helper_Secondary|UnresolvedMonitor)$`, and the full workflow test file passed a syntax check. The log records the commands, Windows R 4.4.2, dependency versions and startup notices. [Run log](monthly-qualtrics-mq-i10.log)

With the clock at May 18, the real collector read the May response and matched `No` and `Site visit still pending` to the April `TrackingFail` for `555901`. The tracker contained exactly that open April row and a May `HealthFail` for `555902`, whose health answer was `Weak Wi-Fi (*)`. The renderer stub ran once and wrote its expected bytes to `DataQAReport - 2026-05-01.pdf`. Qualtrics credential setup, Qualtrics fetch, httr2 request execution and SMTP2GO submission each had zero calls. The monthly log and other read-only inputs retained their hashes. Three parser warnings reproduced MQ-F11. [MQ-I10 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i10-current-report-carries-issues-forward) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

### MQ-I11 Confirmed email submission and duplicate suppression

MQ-I11 passed 20 assertions offline against `f2c0dd2` plus the new test on 2026-12-13. The disposable source tree contained the unchanged MQ-I11 block and its fixture helper as `test-Qualtrics_MQ_I11.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I11$'` exited 0. The SMTP2GO helper tests passed 26 assertions before and after the edit using `^Helper_Email$`. The full report-send test file passed a syntax check. The log records the commands, Windows R 4.4.2, dependency versions, and startup notices. [Run log](monthly-qualtrics-mq-i11.log)

The April report rendered once to a scratch artifact. The one intercepted POST contained the dummy authentication header, a flat array for the maintainer and admin, and the expected filename, MIME type and binary attachment bytes. At submission, the monthly log still matched its original hash. After the HTTP 200 acceptance replay, one April `SendReport` was appended. The historical inputs and active tracker retained their hashes. With the scratch April snapshot removed, a repeat returned normally with zero extra renders or submissions and preserved the log, report and other inputs. No Qualtrics calls occurred. The first invocation reproduced the three MQ-F11 parser warnings. [MQ-I11 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i11-confirmed-email-submission-and-duplicate-suppression) · [SMTP2GO replay](../EXTERNAL_INTERFACES.md#smtp2go-acceptance-replay-for-mq-i11) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

### MQ-I12 HTTP 200 without a successful email

MQ-I12 passed 10 assertions offline against `24a36ae` plus the new test on 2026-12-13. The disposable source tree contained the unchanged MQ-I12 block and the April fixture helper as `test-Qualtrics_MQ_I12.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I12$'` exited 0. The SMTP2GO helper tests passed 26 assertions before and after the edit with `^Helper_Email$`. The full report-send test file passed a syntax check. The log records the commands, Windows R 4.4.2, dependency versions and startup notices. [Run log](monthly-qualtrics-mq-i12.log)

The first HTTP 200 produced `SMTP2GO reported processing failures (accepted 1, failed 1).` with `admin@example.test` and `Synthetic rejection` in the error details. The log and active tracker retained their original hashes. The retry reached the same SMTP2GO endpoint and surfaced `SMTP2GO did not confirm email acceptance.` for zero successes. Each attempt rendered once and submitted the expected scratch attachment bytes. Both attempts preserved the monthly log, active tracker and other saved inputs. There were zero Qualtrics calls. Each render reproduced the three MQ-F11 warnings. [MQ-I12 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i12-http-200-without-a-successful-email) · [SMTP2GO replay](../EXTERNAL_INTERFACES.md#smtp2go-failure-replay-for-mq-i12) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

### MQ-I13 Render failure stops email submission

MQ-I13 passed six assertions offline against `cd99e05` plus the new test on 2026-12-13. The disposable source tree contained only the unchanged MQ-I13 block and the shared April fixture in `test-Qualtrics_MQ_I13.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_I13$'` exited 0. The related email helper tests passed 26 assertions before and after the edit with `^Helper_Email$`. The full report-send test file passed a syntax check. The log records the commands, Windows R 4.4.2, dependency versions and startup notices. [Run log](monthly-qualtrics-mq-i13.log)

With email requested, the renderer was called once for `DataQAReport - 2026-04-01.pdf` and raised `Synthetic April render failure` before writing. That exact error reached the caller. Qualtrics credential setup, Qualtrics fetch, SMTP2GO attachment submission and httr2 request execution each had zero calls. No PDF or other new file appeared. The monthly log and the other scratch files retained their original hashes. Three parser warnings reproduced MQ-F11 before the renderer was entered. [MQ-I13 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i13-render-failure-stops-email-submission) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

### MQ-I14 Render the installed monthly template locally

MQ-I14 passed 13 assertions offline on 2026-12-13. The package at `6f1e64d` built and installed in a scratch library. The separately invoked case ran outside the checkout and used the installed monthly template and the real R Markdown, Pandoc and pdfTeX pipeline. The template-default unit case TC-F18-001 passed all four assertions before and after the case was added. [Run log](monthly-qualtrics-mq-i14.log) · [Installed case](../F18/check_bundled_render.R)

The 152,007-byte `DataQAReport - 2026-04-01.pdf` had the `%PDF-` signature and MD5 `0bdae56c615a412c2a039df905643f6e` in this run. PDF.js extracted `Month of 4 - 2026`, `555901`, `APPA`, `CLAPR001`, and `APCL`. Qualtrics, SMTP2GO and httr2 request execution had zero calls. The installed template inventory and hashes and the hashes of the saved inputs, monthly log, and active unresolved list matched before and after rendering. The collector reproduced the three MQ-F11 warnings. TeX also reported that shell escape was disabled. [MQ-I14 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i14-render-the-installed-monthly-template-locally) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

Windows R 4.4.2, rmarkdown 2.31, Pandoc 3.8.3, pdfTeX 1.40.26 (TeX Live 2024), Deno 2.4.5, and PDF.js 2.8.335 were used. The first render stopped at LaTeX. A minimal R Markdown document reproduced TeX's emergency stop when the input path contained the `ACCOUN~2` short directory name. Setting `TMPDIR`, `TMP` and `TEMP` to the full spelling of the same scratch path restored both renders. The successful run used a scratch copy of the existing TinyTeX toolchain because the original AppData executable could not resolve its installation path in the test environment. The run log records the failed attempt, the diagnostic, and the successful command. [Run log](monthly-qualtrics-mq-i14.log) · [PDF.js extractor](../F18/extract_pdf_text.mjs)

For a repeat run with RStudio's bundled Deno and PDF.js, set the three temporary-directory variables to an existing full scratch path, set `DENO_DIR` inside scratch, and put the local TeX bin directory on `PATH`. Run outside the checkout. `$readPermission` is a single `--allow-read=...` argument that allows the scratch tree, extractor script and local PDF.js installation. The R script appends the PDF path to the extractor arguments.

```powershell
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla $checker $scratchLibrary $pandocDirectory `
  MQ-I14 $deno run --no-config --no-remote --cached-only --unstable-detect-cjs `
  $readPermission $extractorScript $pdfjsModule
```

### MQ-B01 The monthly invitation identifies the review cycle

MQ-B01 passed nine assertions offline against `407f782` plus the new case on 2026-12-13. Stage only `MQ-B01` from `test-Workflow_QualtricsMonthlyAcceptance.R` as `test-Qualtrics_MQ_B01.R` in the disposable source tree. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_B01$'` exited 0. The related request helper tests passed 41 assertions before and after using `^Qualtrics_Helper_Main$`. The runtime was Windows R 4.4.2 with testthat 3.2.3, httr2 1.1.2, withr 3.0.2 and jsonlite 1.9.1. [Run log](monthly-qualtrics-mq-b01.log)

The May 4 replay made one POST each for the list, analyst contact and distribution. The distribution subject was `Monthly CAMN monitor Quality Assurance survey - month of 05-2026` and the link referenced the logged May survey `SV_N7dF396X`. The log kept its original bytes through submission. Mocked acceptance added one `SendSurvey` dated `2026-05-01` and preserved the two creation entries and the roster. Request serialization and local logging are verified by this replay. Live delivery and the provider's required recipient fields remain outside this run. [MQ-B01 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b01-the-monthly-invitation-identifies-the-review-cycle) · [Qualtrics replay](../EXTERNAL_INTERFACES.md#qualtrics-invitation-replay-for-mq-b01) · [MQ-F09](../MONTHLY_QUALTRICS/MQ-F09.md)

The initial run passed the invitation checks and failed an unsupported assertion that the distribution ID would occupy the new row's `SaveData`. The approved contract calls for the dated action after acceptance, so the revised test verifies the new row's date and action and preserves the full earlier rows. Both runs are recorded in the log. [Send-log decision](../DECISION_LOG.md#monthly-invitation-and-repeat-submissions) · [Writer help](../../man/write_to_monthly_log.Rd)

### MQ-B02 The PurpleAir checklist covers each eligible device

MQ-B02 passed sixteen assertions offline using package source at `407f782` and the new case on 2026-12-13. The disposable tree contained only the unchanged MQ-B02 block as `test-Qualtrics_MQ_B02.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_B02$'` exited 0. The related request and workbook units passed 44 assertions before and after using `^Qualtrics_(Helper_Main|WorkbookHeaders)$`. The runtime was Windows R 4.4.2 with testthat 3.2.3, httr2 1.1.2, openxlsx 4.2.8 and readxl 1.4.3. [Run log](monthly-qualtrics-mq-b02.log)

Each variant replayed six calls, one GET and PUT each for `QID1`, `QID66` and `QID67`. Both captured checklists displayed `1234, PurpleAir, Shared site` and `654321, PurpleAir, Shared site` exactly once. The private `34567` in the second workbook did not appear. Each real May snapshot matched its source workbook. The update logs kept their original hashes through the PUT requests and then gained one `UpdateMonthlyTemplate` dated `2026-05-18`. The source workbooks, shortlists and trackers retained their hashes. Live routing remains open under MQ-F03. [MQ-B02 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b02-the-purpleair-checklist-covers-each-eligible-device) · [Replay contract](../EXTERNAL_INTERFACES.md#qualtrics-checklist-replay-for-mq-b02) · [MQ-F03](../MONTHLY_QUALTRICS/MQ-F03.md)

### MQ-B03 Report data associates a resolved repeat issue with its note

MQ-B03 passed nine assertions offline against `cd758fb` plus the new case on 2026-12-13. The disposable source tree staged only MQ-B03 as `test-Qualtrics_MQ_B03.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_B03$'` exited 0. The related helper units passed fourteen assertions before and after with `^Qualtrics_Helper_Secondary$`. The runtime was Windows R 4.4.2 with testthat 3.2.3, qualtRics 3.2.0, httr2 1.1.2, openxlsx 4.2.8, readxl 1.4.3 and dplyr 1.2.1. [Run log](monthly-qualtrics-mq-b03.log)

The replay called credential setup once with `install = FALSE` and fetched the logged May survey once. The real retrieval wrote both May CSVs and both file pointers to the selected root. No HTTP requests reached the transport guard. The report used the replayed May response. For device `1234`, the output associated the following resolutions and notes even though the tracker, resolution columns and note columns listed the issues in different orders.

| Issue month | Reason | Resolved | Note |
| --- | --- | --- | --- |
| March | `HealthFail` | `Yes` | Repeated in April, follow the April record |
| April | `DataArchiveFail` | `No` | Archived file check pending |
| April | `HealthFail` | `No` | Maintenance visit still pending |

The original input hashes matched after retrieval and collection. The saved response, question descriptions, and log also retained their hashes during collection. Three parser warnings reproduced MQ-F11. [MQ-B03 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b03-report-data-associates-a-resolved-repeat-issue-with-its-note) · [Qualtrics replay](../EXTERNAL_INTERFACES.md#qualtrics-issue-review-replay-for-mq-b03) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

### MQ-B04 Resolved issues leave the active tracker

MQ-B04 ran against `cd758fb` plus the new case on 2026-12-13. The disposable source tree staged only MQ-B04 as `test-Qualtrics_MQ_B04.R`. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_MQ_B04$'` exited 1 with nine assertions passed and one failed. The related helper baseline passed 38 assertions under `^Qualtrics_(Helper_Secondary|UnresolvedMonitor|Monthly_UpdateTemplateSurvey)$`. The run used Windows R 4.4.2, rmarkdown 2.31, Pandoc 3.8.3 and pdfTeX 1.40.26 from TeX Live 2024. The PDF toolchain ran from scratch with full temporary paths as verified in MQ-I14. [Run log](monthly-qualtrics-mq-b04.log) · [Toolchain evidence](#mq-i14-render-the-installed-monthly-template-locally)

The May pipeline produced the 152,365-byte `DataQAReport - 2026-05-01.pdf` with a `%PDF-` signature and zero outbound requests. The active tracker contained two `HealthFail` rows for device `1234`, March `Yes` and April `No`. The original assertion expected only April `No`. The June updater used the tracker as written, replayed one GET and PUT each for `QID1`, `QID66` and `QID67`, and offered only the April row in both follow-up questions. Its June snapshot matched the source workbook and its log contained the one dated update marker. The saved May inputs and monthly send log retained their original hashes. The run reproduced three MQ-F11 parser warnings and the expected notice that TeX shell escape was disabled. [MQ-B04 procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b04-the-next-survey-offers-only-open-issues) · [Finding disposition](../MONTHLY_QUALTRICS/MQ-F04.md)

The user initially deferred the correction. The requirement was later clarified to allow resolved rows in the CSV issue log. [Original deferral](../DECISION_LOG.md#monthly-qualtrics-integration-resumption) · [Tracker decision](../DECISION_LOG.md#resolved-rows-in-the-monthly-issue-log)

### MQ-B04 Revised tracker assertion

An assertion-only check under `Rscript --vanilla -` on Windows R 4.4.2 parsed and evaluated the revised tracker assertion using the tracker rows captured in the original run log. It accepted the recorded rows, the April-only rows and the recorded rows in reverse order. It rejected a missing April row, an incorrectly open March row and a duplicate April row. The command exited 0 with the existing locale and testthat build-version notices. A full MQ-B04 rerun remains pending under the monthly procedure. [Updated assertion](../../tests/testthat/test-Workflow_QualtricsMonthlyAcceptance.R) · [Original run log](monthly-qualtrics-mq-b04.log) · [Monthly procedure](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test)

### MQ-F01 Monthly one-analyst validation

The offline runner used an isolated source copy, Windows R 4.4.2 and synthetic CSVs. `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_Helper_Secondary$'` passed 14 assertions before the change. The same runner with `^(Qualtrics_Helper_(Main|LogicAndFlow|Secondary)|Qualtrics_UnresolvedMonitor|Helper_Email)$` passed 103 assertions after the change, including 19 in `Qualtrics_Helper_Secondary` and five for the new cases. `R CMD build --no-build-vignettes --no-manual <copy>` exited 0. Runs reported the existing Windows locale warnings, and testthat reported it was built under R 4.4.3. Send and report integration replays were outside these runs. [Reader tests](../../tests/testthat/test-Qualtrics_Helper_Secondary.R) · [Mutation results](../MUTATION_REPORT.md#mq-f01-one-analyst-input-validation)

### MQ-F02 Confirmation before monthly creation logging

On Windows R 4.4.2, `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_Helper_(Main|Secondary)$'` passed 60 baseline assertions against `f7ccb87`. The same runner with `^Qualtrics_(Helper_(Main|Secondary)|Monthly_CreateSurvey)$` passed all 77 assertions including the 17 in MQ-F02-U01. The unit case used a scratch pending file, mocked package API helpers, and an in-memory completion log. `R CMD build --no-build-vignettes --no-manual <copy>` exited 0. Output included the existing Windows locale warnings and the testthat notice for R 4.4.3. The MQ-I03 integration replay was outside these runs. [Unit test](../../tests/testthat/test-Qualtrics_Monthly_CreateSurvey.R) · [Mutation results](../MUTATION_REPORT.md#mq-f02-publication-and-retry)

### MQ-F03 Qualtrics question routing

On Windows R 4.4.2, `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_(Helper_(Main|LogicAndFlow)|Monthly_UpdateTemplateSurvey)$'` passed 58 baseline assertions. The same runner with `^Qualtrics_(Helper_(Main|LogicAndFlow)|Monthly_(CreateSurvey|UpdateTemplateSurvey))$` passed 81 assertions, including six added assertions across the four host-routing unit cases and the 17 from MQ-F02. `R CMD build --no-build-vignettes --no-manual <copy>` exited 0. The runs reported the existing Windows locale warnings and the testthat build-version notice. Monthly and weekly integration replays were outside these runs. [Mutation results](../MUTATION_REPORT.md#mq-f03-question-host-routing) · [Weekly API evidence](../EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing)

### MQ-F05 Snapshot helper help

An isolated `Rscript --vanilla -` probe on Windows R 4.4.2 passed. It parsed `man/copy_original_QAMonitorFile.Rd` with `tools::parse_Rd()`, passed `tools::checkRd()`, and found `invisible(TRUE)` in the rendered help. It sourced the helper, copied a synthetic workbook dated May 18 to `CAMNMonitorTracking_2026-05-01.xlsx`, verified matching file hashes, and observed `list(value = TRUE, visible = FALSE)` from `withVisible()`. The command exited 0 with existing Windows locale warnings. [Help](../../man/copy_original_QAMonitorFile.Rd) · [Finding](../MONTHLY_QUALTRICS/MQ-F05.md)

### MQ-F07 Monthly template update prerequisite

On Windows R 4.4.2, `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_(Helper_(Main|Secondary)|Monthly_CreateSurvey)$'` passed 79 baseline assertions and 89 assertions after the change. The 10 MQ-F07-U01 assertions exercised the selected update CSV and stubbed the Qualtrics and completion-log calls. A missing, empty or stale selected update log blocked import, and one or two valid May markers allowed it. `R CMD build --no-build-vignettes --no-manual <copy>` exited 0. The runs reported the existing Windows locale warnings and the testthat build-version notice. MQ-I03 was outside these runs. [Unit test](../../tests/testthat/test-Qualtrics_Monthly_CreateSurvey.R) · [Mutation results](../MUTATION_REPORT.md#mq-f07-template-update-prerequisite)

### MQ-F08 Empty monthly response export

On Windows R 4.4.2, `Rscript --vanilla verification/F01/run_tests.R <copy> '^Qualtrics_(Helper_(Main|Secondary)|Monthly_CreateSurvey)$'` passed 89 baseline assertions. The same runner with `^Qualtrics_(Helper_(Main|Secondary)|Monthly_(CreateSurvey|RetrieveSurvey))$` passed all 97 assertions after the change, including eight for MQ-F08-U01. The zero-row client return preserved both scratch CSV hashes and made zero calls to the retrieval logger. A one-row retry wrote both exports and called both retrieval actions. `R CMD build --no-build-vignettes --no-manual <copy>` exited 0. Runs reported existing locale and testthat build-version warnings. Weekly implementation and integration testing remain in the weekly suite. [Unit test](../../tests/testthat/test-Qualtrics_Monthly_RetrieveSurvey.R) · [Mutation results](../MUTATION_REPORT.md#mq-f08-empty-export-guard) · [Weekly case](../../test-plan/INTEGRATION_TEST_PLAN.md#weekly-empty-response-export)

### MQ-F11 Monthly template naming examples

An offline `Rscript --vanilla -` check on Windows R 4.4.2 read the three CSV excerpts from the template naming guide. The shortlist excerpt matched the packaged rows. The package's monthly readers parsed the example response and question-description CSVs in a scratch folder. The monitor example yielded device `555901` and answer `Online`. Both follow-up columns described its March `HealthFail`, and the response contained `Yes` and `Reconnected at site`. The mixed question map produced the three expected warnings. The command exited 0 with existing Windows locale warnings. [Template naming guide](../../human_doc/Qualtrics_Monthly_Template_Naming.md) · [MQ-F11](../MONTHLY_QUALTRICS/MQ-F11.md)

### Monthly Qualtrics final scan

On 2026-12-13, the scan used `dev` at `f53b16c`. It checked all 18 numbered integration and acceptance cases against the plan and traceability, including the separately invoked MQ-I14 installed PDF runner, and verified the locations of all nine monthly fix regression IDs. The offline unit run passed 45 cases and 175 assertions across 12 files. The source package built successfully on Windows R 4.4.2. The runner reported the existing locale and testthat build-version warnings. [Monthly plan](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md) · [Traceability](../TRACEABILITY.csv) · [Session handoff](../SESSION_HANDOFF.md)

The run used a disposable copy of the tracked package sources. The three `MonthlyQualtrics_ReviewUnit_*` files contained only the original helper definitions and selected unit cases from the following files. The package build used a separate copy of the tracked files without those temporary case extracts.

| Scratch unit file suffix | Original file | Cases |
| --- | --- | --- |
| `Host` | `test-Qualtrics_DistributionHost.R` | TC-F08-001 and TC-F08-002 |
| `Workbook` | `test-Qualtrics_WorkflowFiles.R` | TC-F20-009 and TC-F20-010 |
| `TemplatePaths` | `test-Report_TemplatePaths.R` | TC-F18-001 |

```powershell
$monthlyUnitFilter = '^(Helper_Email|Qualtrics_(Helper_(Main|LogicAndFlow|Secondary)|Monthly_(CreateSurvey|RetrieveSurvey|UpdateTemplateSurvey)|UnresolvedMonitor|WorkbookHeaders)|MonthlyQualtrics_ReviewUnit_(Host|Workbook|TemplatePaths))$'
Rscript.exe --vanilla verification/F01/run_tests.R $monthlySourceCopy $monthlyUnitFilter
R.exe CMD build --no-build-vignettes --no-manual $monthlyBuildSource
```

The documentation scan found that `qualtrics_update_monthly_template_survey()` and `update_list_unresolved_monitor_qualtrics()` still described their success return as `NULL`. Both topics now document `invisible(TRUE)`. A scoped `Rscript --vanilla -` probe stubbed the external and file-operation helpers, observed `list(value = TRUE, visible = FALSE)` from both public entry points, and passed `tools::checkRd()` for both help topics. The refreshed source build and internal Markdown link check passed. [Template update help](../../man/qualtrics_update_monthly_template_survey.Rd) · [Follow-up update help](../../man/update_list_unresolved_monitor_qualtrics.Rd)

The monthly workflow replays, planned integration mutations, and live provider checks were outside this scan. The MQ-I01 replay still accepts the original proxy host alongside USF, so the current routing result comes from the focused unit tests. MQ-I03 and MQ-B04 remain priority reruns for the changed creation guards and tracker assertion. [Pending verification](../SESSION_HANDOFF.md#monthly-verification-still-pending) · [Monthly procedures](../../test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test)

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

## Confirmation for incomplete downloads

On 2026-12-14, the `^Download_` baseline passed at `e6f0704`. After the change, `Rscript.exe --vanilla verification/F01/run_tests.R . <filter>` passed 33 offline test contexts with exit 0. The filter included all `test-*.R` contexts except `Qualtrics_ReportSendLog`, `Qualtrics_WorkflowFiles`, `Workflow_QualtricsMonthlyAcceptance`, and `Workflow_QualtricsMonthlyResponses`, which contain monthly Qualtrics integration cases with a separate run procedure. The run used Windows R 4.4.2, testthat 3.2.3, mockery 0.4.5, httr2 1.1.2, purrr 1.0.2, and dplyr 1.2.1. It emitted locale, dependency-build, and existing regression warnings. [Requirement](../REQUIREMENTS.md#req-f03-001-confirmation-for-incomplete-monthly-downloads) · [Test design](../TEST_DESIGN.md#req-f03-001-failure-console-log-and-retry-oracles)

PurpleAir replay preserved 14 successful histories and logged completion after `Y`. Clarity archived the two available hourly CSVs after `Y`, preserved the empty log and archive after `N`, and logged completion without CSVs when all four requests failed and the user accepted. The replay also checked that the prompt came before writes and that completed months were skipped. The source build passed with `R CMD build --no-build-vignettes --no-manual`, and both regenerated help pages passed `tools::checkRd(encoding = "UTF-8", def_enc = TRUE)`. The checks used synthetic and recorded HTTP inputs. [Mutation results](../MUTATION_REPORT.md#monthly-download-confirmation)

## Monthly download automation modes

On Windows R 4.4.2, the baseline passed at `82ad770` with `Rscript.exe --vanilla verification/F01/run_tests.R . '^(Download_|Clarity_HistoricalReport$)'`. The updated focused run used `^(Download_|Clarity_HistoricalReport$|Records_Folder$|Workflow_Dates$)` and passed, including TC-DL-MODE-001 through TC-DL-MODE-004. The broader run passed 34 offline test groups. It used the same monthly Qualtrics exclusions as the confirmation run above. The runs used synthetic credentials, reported existing warnings, and made no live provider requests.

The regenerated help pages passed `tools::checkRd(encoding = "UTF-8", def_enc = TRUE)`. A source build passed with `R CMD build --no-build-vignettes --no-manual`. [Test design](../TEST_DESIGN.md#req-f03-002-monthly-download-automation-modes) · [Mutation result](../MUTATION_REPORT.md#monthly-download-automation-modes)
