# Verification report

Investigation date: 2026-12-10 (America/New_York).

The completed offline download section and the Monthly Qualtrics Survey starting point are in the [session handoff](SESSION_HANDOFF.md).

## Monthly analysis report output

On 2026-12-14, the baseline at `feb93a3` passed the existing source suite, and the new checks reproduced the reported legend text in the knitted PM2.5 and NO2 boxplot sections. The final source suite passed 190 cases and 1,257 assertions with 62 warnings and zero skips. The focused run passed 50 cases and 318 assertions. Four mutations in isolated copies were detected. The runs used R 4.4.2, ggplot2 4.0.3, rmarkdown 2.31 and Pandoc 3.8.3 on Windows. [Test design](TEST_DESIGN.md#monthly-analysis-report-output) · [Mutations](MUTATION_REPORT.md#monthly-analysis-report-output)

The package built and installed in a scratch library. The installed probe confirmed that bundled and custom templates wrote into `Analysis-Report/2026-04/` and the custom HTML report embedded its plot. The PDF probe used actual scratch Clarity, Clarity reference and PurpleAir CSVs and a monitor workbook. PDF.js extracted the report text and confirmed charts, measurement cutoff notes and the absence of the ggplot2 diagnostic in both monthly PDFs. The archived input hashes matched before and after rendering. The PM2.5 and NO2 templates also knitted with their expected 134 and 325 cutoff entries in the separate regression fixture. [Installed probe](F18/check_bundled_render.R) · [Template knit probe](F13/check_report_output.R)

The source checks ran through `testthat::test_local()` with and without the analysis, report routing, setup, records and date filter. The installed checks used `R CMD build --no-build-vignettes`, `R CMD INSTALL`, and both report probes with local Pandoc. The PDF run called `render_monthly_analysis_reports(as.Date("2026-04-16"), ...)` with the installed bundled templates and local pdfTeX. The five updated help topics passed `tools::checkRd()`.

`R CMD check --no-manual --ignore-vignettes --no-tests --no-examples` completed on the final build and baseline `c564449` with one warning and four notes each. The only diagnostic difference was that the final check no longer lists knitr as an unused import.

## Monthly Qualtrics Survey planning and sequence change

On 2026-12-12, the user moved Monthly Qualtrics Survey ahead of instant report and analysis. Monthly case development started with helper tests and paused before each integration case for review of third-party responses and file access. On 2026-12-13, the user selected Weekly Qualtrics Survey as the next suite after the monthly handoff. [Monthly procedure decision](DECISION_LOG.md#monthly-qualtrics-suite-sequence-and-integration-pauses) · [Current sequence](DECISION_LOG.md#weekly-qualtrics-suite-next)

Planning basis was `dev` at `f5980bc`. The procedures cover eight White-box helper test groups, fourteen White-box integration cases, and four Black-box acceptance cases informed by the standalone SOP. The current requirement allows resolved rows to remain in the monthly issue log. [Monthly procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md) · [Tracker decision](DECISION_LOG.md#resolved-rows-in-the-monthly-issue-log) · [Traceability](TRACEABILITY.csv) · [Findings](FINDINGS.md#monthly-qualtrics-survey-planning-findings)

## Monthly Qualtrics Survey unit execution

The offline baseline passed 18 existing unit cases. The final scoped run passed 34 cases across nine files, including 16 new cases spanning MQ-U01 through MQ-U08. The package source build passed. Three isolated mutations were detected by the intended unit assertions and the original source hashes matched after restoration. [Execution evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-survey-unit-run) · [Mutations](MUTATION_REPORT.md#monthly-qualtrics-survey-mutations)

The installed-package unit run covered 347 of 709 instrumented lines in the five helper and template source files. The denominator includes workflow and other Qualtrics paths outside the unit selection. Coverage is by line. [Coverage log](TEST_SUITE/monthly-qualtrics-unit-coverage.log)

## Monthly Qualtrics Survey template integration

MQ-I01 passed 20 assertions covering the three Qualtrics question GET/PUT pairs, workbook and CSV handoffs, and completion logging. MQ-I02 passed six assertions for a 503 during the second question update. The workflow propagated the HTTP error, stopped before QID67, retained the copied snapshot, and left the logs and imports intact. Both cases use synthetic responses based on the official API guide. Each monthly survey inconsistency has its own finding file. [Case evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-template-integration) · [API evidence](EXTERNAL_INTERFACES.md#qualtrics-question-replay-for-mq-i01) · [Findings index](FINDINGS.md#monthly-qualtrics-survey-planning-findings)

## Monthly Qualtrics Survey creation contract

The shared monthly and weekly QSF helper uses the Qualtrics multipart Import Survey endpoint. The current helper suite passed all 43 assertions. The initial source build passed, and MQ-I03 passed 15 assertions covering the export, import, activation, publication, and scratch log behavior on repeat creation. MQ-F06 is listed under **Live check needed** for provider acceptance of the API-exported QSF and subsequent activation and publication. [Execution evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-create-request-contract) · [Qualtrics Import Survey](https://developer-docs.qualtrics.com/docs/public-api/surveys/import-survey/) · [Live check needed](FINDINGS.md#live-check-needed)

## Monthly Qualtrics Survey distribution

MQ-I04 passed 14 assertions offline. It submitted the May survey with a Multiple link to the selected roster's analyst, recorded one `SendSurvey` after mocked request acceptance, and skipped the repeat. MQ-I05 passed six assertions. It surfaced the mocked HTTP 500 and preserved the roster and monthly log without recording `SendSurvey`. A later run remains eligible to retry. Live recipient compatibility remains **Need reverify**. [Execution evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-distribution) · [Recipient finding](MONTHLY_QUALTRICS/MQ-F09.md)

The user confirmed that the Multiple link can stay open after the deadline. Scheduled retrieval has ended by then, so subsequent submissions leave the saved report inputs unchanged unless someone intervenes manually. MQ-F10 is closed by user decision. The protocol requires consulting `human_doc/` and asking the user to resolve specification gaps before integration testing. [User decision](DECISION_LOG.md#monthly-invitation-and-repeat-submissions) · [Deadline finding](MONTHLY_QUALTRICS/MQ-F10.md) · [Protocol](../TESTING_PROTOCOL.md#13-execution-workflow)

## Monthly Qualtrics Survey response retrieval

MQ-I06 passed nine assertions offline. Using `RecipientEmail`, the workflow saved only the analyst's latest of three unsorted submissions. It fetched the April survey from the selected root, saved the question descriptions, wrote both April log pointers, and preserved the decoy files. MQ-I07 passed six assertions for a thrown export error. The error reached the caller and both saved CSVs and the monthly log were byte-identical afterward. [Execution evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-response-retrieval)

The user confirmed that an empty export also requires an error and no new retrieval entries. MQ-F08 added an immediate check after the client fetch. The focused suite passed 97 assertions, the package built, and the regression detected both guard mutations. The weekly plan includes a case with the same zero-row client return and a valid retry. [User decision](DECISION_LOG.md#failed-or-unusable-monthly-response-export) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f08-empty-monthly-response-export) · [Weekly case](../test-plan/INTEGRATION_TEST_PLAN.md#weekly-empty-response-export)

## Monthly Qualtrics Survey historical report

MQ-I08 passed 11 assertions offline. The historical report used the newly retrieved April response and April workbook, recognized the analyst's submission, and joined the March issue to its resolution and note. The renderer stub wrote the expected scratch path. The active issue tracker and decoy files retained their original bytes, and the monthly log gained only retrieval pointers. The parser emitted three warnings on the mixed question descriptions. [Execution evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-historical-report) · [Parsing finding](MONTHLY_QUALTRICS/MQ-F11.md)

MQ-I09 passed five assertions offline. With email requested, the April report raised an error naming the missing question-description CSV in the selected root despite the matching file in the default root. No external, submission or render calls occurred, and both scratch roots retained their original files and hashes. The related helper baseline and regression runs also passed. [MQ-I09 evidence](TEST_SUITE/RESULTS.md#mq-i09-missing-historical-question-file)

## Monthly Qualtrics Survey current report

MQ-I10 passed eight assertions offline. The May report carried forward the open April `TrackingFail` for `555901` and added one May `HealthFail` for `555902`. The renderer stub wrote one May report, the monthly log retained its bytes, and there were zero external calls. The three existing mixed-description warnings were reproduced and recorded under MQ-F11. [MQ-I10 evidence](TEST_SUITE/RESULTS.md#mq-i10-current-report-carries-issues-forward) · [MQ-F11](MONTHLY_QUALTRICS/MQ-F11.md)

## Monthly Qualtrics Survey report submission

MQ-I11 passed 20 assertions offline. A single intercepted SMTP2GO request carried the correct recipients and PDF attachment. The April log gained one `SendReport` after mocked acceptance. With the scratch snapshot removed, a repeat preserved the log and report and made zero further render or submission calls. The related email helper units also passed. [MQ-I11 evidence](TEST_SUITE/RESULTS.md#mq-i11-confirmed-email-submission-and-duplicate-suppression)

MQ-I12 passed 10 assertions offline. The April report surfaced the partial rejection from the first HTTP 200 and reached submission again on retry. The second HTTP 200 with zero successes raised the missing-acceptance error. Both attempts preserved the log and active tracker. The two renders reproduced the three existing parser warnings each. [MQ-I12 evidence](TEST_SUITE/RESULTS.md#mq-i12-http-200-without-a-successful-email) · [MQ-F11](MONTHLY_QUALTRICS/MQ-F11.md)

MQ-I13 passed six assertions offline. With email requested, the April report surfaced the renderer error before producing a file or attempting submission. The scratch file inventory and monthly log retained their original contents. [MQ-I13 evidence](TEST_SUITE/RESULTS.md#mq-i13-render-failure-stops-email-submission)

## Monthly Qualtrics Survey installed PDF

MQ-I14 passed 13 assertions offline. The installed monthly template produced the April PDF with its expected signature, subtitle, PurpleAir and Clarity IDs, and site codes. The installed template files and the scratch tracker, log and report inputs retained their original hashes. A diagnostic run reproduced the initial LaTeX failure with a short Windows path. Using the full scratch path fixed it. [MQ-I14 evidence](TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally)

## Monthly Qualtrics Survey acceptance cases

MQ-B01 passed nine assertions offline. The serialized May 4 invitation named `05-2026` and pointed to the May survey for the review of April measurements. After mocked acceptance, the log gained one May `SendSurvey` while retaining its previous rows. The first run exposed an unsupported test assertion about `SaveData`. The revised assertion verified the documented marker. [MQ-B01 evidence](TEST_SUITE/RESULTS.md#mq-b01-the-monthly-invitation-identifies-the-review-cycle)

MQ-B02 passed sixteen assertions offline. Both captured checklists displayed the public indexes `1234` and `654321` exactly once at the shared site. The list excluded private device `34567` when that row was present. Both runs wrote a May snapshot matching the source workbook and one dated update marker after the question writes. [MQ-B02 evidence](TEST_SUITE/RESULTS.md#mq-b02-the-purpleair-checklist-covers-each-eligible-device)

MQ-B03 passed nine assertions offline. The actual May response and question-description files fed the report collector. Its output retained the `Yes` and explanatory note for March maintenance, and it paired each of the two April `No` answers with its own note. Collection preserved the active tracker and saved files. [MQ-B03 evidence](TEST_SUITE/RESULTS.md#mq-b03-report-data-associates-a-resolved-repeat-issue-with-its-note)

The original MQ-B04 run passed nine assertions and failed the tracker assertion. The real May PDF rendered and the June question replays contained only the open April issue. The tracker also retained March's resolved issue, which the user subsequently accepted as part of the issue log. The revised tracker assertion accepts the recorded rows, pending a full case rerun. [MQ-B04 evidence](TEST_SUITE/RESULTS.md#mq-b04-resolved-issues-leave-the-active-tracker) · [Tracker assertion check](TEST_SUITE/RESULTS.md#mq-b04-revised-tracker-assertion) · [Finding disposition](MONTHLY_QUALTRICS/MQ-F04.md)

## Monthly Qualtrics Survey stage dependencies

The user confirmed the sequence for each month. At least one successful template update in the selected month precedes a new import. Creation precedes distribution. Distribution and at least one response precede retrieval. Saved retrieval outputs precede report generation and email. The log actions coordinate the handoffs. The update gate passed its unit regression, while response availability before retrieval remains under review. [Decision](DECISION_LOG.md#monthly-qualtrics-workflow-order-and-log-gates) · [Stage and log mapping](REQUIREMENTS.md#monthly-qualtrics-stage-dependencies)

## Monthly Qualtrics findings review checkpoint

Test execution paused after MQ-I08 for findings review. The user subsequently approved MQ-I09 through MQ-I14 and MQ-B01 through MQ-B04, deferred the review, and asked to continue recording findings and pause on unclear or conflicting information. MQ-I01 through MQ-I14 and MQ-B01 through MQ-B03 passed for their offline scope. The user later closed MQ-F04 as acceptable tracker behavior. The planned integration mutations and full mixed monthly suite await review under the monthly procedure. [Resumption decision](DECISION_LOG.md#monthly-qualtrics-integration-resumption) · [Tracker decision](DECISION_LOG.md#resolved-rows-in-the-monthly-issue-log) · [Pending verification](SESSION_HANDOFF.md#monthly-verification-still-pending)

## Monthly one-analyst validation

MQ-F01 now stops monthly roster and saved response reads that contain more than one analyst. The file-reader regressions and related units passed with 103 assertions. Both targeted mutations were detected and the source package built successfully. The monthly integration cases were outside these runs. [Finding](MONTHLY_QUALTRICS/MQ-F01.md) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f01-monthly-one-analyst-validation)

## Monthly creation confirmation

MQ-F02 now records `CreateSurvey` after publication is confirmed for the imported survey ID. The targeted run passed 77 assertions, including activation failure, publication failure, unpublished and wrong-survey responses, retry and final logging. The package built, and the unit regression detected all three targeted mutations. The MQ-I03 integration replay was outside these runs. [Finding](MONTHLY_QUALTRICS/MQ-F02.md) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f02-confirmation-before-monthly-creation-logging)

## Qualtrics question routing

MQ-F03 standardizes question requests on USF by default and propagates the caller's host through monthly and weekly template updaters. The focused offline run passed 81 assertions and the source build passed. Four route mutations failed at the expected checks. The weekly test plans link to the reusable API contracts and response fixtures. Integration replays and live routing remain outside this evidence. [Finding](MONTHLY_QUALTRICS/MQ-F03.md) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f03-qualtrics-question-routing) · [Weekly API evidence](EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing)

## Monthly snapshot helper help

MQ-F05 closed after the package help documented the snapshot helper's `invisible(TRUE)` return. The help passed `checkRd()` and a synthetic snapshot probe confirmed the documented return and matching file hashes. [Finding](MONTHLY_QUALTRICS/MQ-F05.md) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f05-snapshot-helper-help)

## Monthly template update prerequisite

MQ-F07 now checks the selected update log for at least one monthly template update in the target calendar month before a new survey import. The focused offline run passed 89 assertions and the source build passed. The regression detected stale-date acceptance, an exactly-one requirement, and a weekly action satisfying the monthly gate. A post-change MQ-I03 replay remains pending. [Finding](MONTHLY_QUALTRICS/MQ-F07.md) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f07-monthly-template-update-prerequisite)

## Monthly Qualtrics template naming guidance

MQ-F11 closed after the user chose to retain the parser behavior and document the exported tags and column formats. An offline check compared the documented shortlist rows with the packaged list and parsed both CSV excerpts using the monthly readers. The expected values and three known warnings were reproduced. [Template naming guide](../human_doc/Qualtrics_Monthly_Template_Naming.md) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f11-monthly-template-naming-examples)

## Monthly Qualtrics final scan

At `f53b16c`, the focused offline unit run passed 45 cases and 175 assertions across 12 files, and the package source built successfully. All 18 numbered integration and acceptance cases mapped to the plan, tests, and traceability. Those workflow results remain the original executions. The handoff records the priority post-change replays, four planned integration mutations, open live checks, and the weekly starting point. [Execution evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-final-scan) · [Session handoff](SESSION_HANDOFF.md)

## Initial investigation and follow-up evidence

Initial scope: `TESTING_PROTOCOL.md` step 1, repository investigation only, as requested by the user. During that phase steps 2-13 were not executed and production source/tests were not changed. The user subsequently approved F-01 through F-03, F-04A records-folder propagation, F-05 Clarity Celsius and F-16 test-setup cleanup; bounded implementations/checks are reported below. This is not completion of all protocol steps repository-wide.

Baseline: branch `dev`, commit `5a68792acb9af319679542cc443aa478f2139d5b` (`CoAirSensor` 0.1.0). Initially untracked: `AGENT.md`, `TESTING_PROTOCOL.md`, `human_doc/`, and `packageHelperCode/SensorCountGraph.R`. These pre-existing files are investigation inputs and must be preserved.

Step 1 is complete. The approved fixes for F-01 through F-17, F-19, and F-20 are resolved within their stated scopes. The latest full-suite run passes with recorded warnings. F-18 release documentation and comments are deferred.

The investigation and earlier fix sections preserve historical evidence, including their former F-16 blockers. The scope of each decision is recorded separately. [Decision log](DECISION_LOG.md).

## Investigation outcome

The approved F-06 correction classifies Clarity's raw internal humidity field so it uses the documented strict threshold of 101% or a supplied override. Three regressions and the full suite passed. The synthetic example exercised the helper and report summary function. Full report rendering was outside the check's scope. [F06/RESOLUTION.md](F06/RESOLUTION.md).

The approved F-07 change retains first-file retrieval, prints the polling guide, warns on additional URLs, and surfaces contextual retrieval errors. The mocked monthly workflow verified that a failure preserves the log and allows retry. [F07/RESOLUTION.md](F07/RESOLUTION.md).

The approved F-08 change uses `base_url` for Qualtrics mailing-list creation, contact addition and distribution. Offline tests captured both the default USF and explicitly selected request destinations for all three send workflows. [F08/RESOLUTION.md](F08/RESOLUTION.md).

The approved F-09 setup change confirms replacements, preserves other settings, and provides SMTP2GO setup instructions and a sender prompt. Verification used scripted inputs and temporary environment files, with folder and workbook creation replaced by test functions. [F09/RESOLUTION.md](F09/RESOLUTION.md).

The approved F-10 correction gives missing-only cells a yellow background at exactly 75% completeness in both the recent and archived tables for Clarity and PurpleAir. Tests exercised the actual cell styles before PDF rendering. [F10/RESOLUTION.md](F10/RESOLUTION.md).

SOP v4 records the approved F-11 inclusive trend cutoff, more-than-12-hour flat-run boundary and PM2.5 spike units. The programmatic checks verified the changed rule paragraphs, revision header and change record. [F11/RESOLUTION.md](F11/RESOLUTION.md).

The approved F-12 correction identifies the 35 µg/m³ PM2.5 line as a 24-hour reference and explains its reference-only use on each affected plot. The NO2 template arguments now agree with their hourly inputs. [F12/RESOLUTION.md](F12/RESOLUTION.md).

The approved F-13 changes retain the 500 limit in descriptive tables and constrain the PM2.5 and NO2 plot displays to 0–60 after calculation of the plot statistics. Readings above 60 are listed with their timestamps beneath the plots. The analysis and both instant reports accept `timezone` with fixed UTC−05 as the default. The analytical reports include reference monitors only in calibrated results. [F13/RESOLUTION.md](F13/RESOLUTION.md).

The approved F-14 archive correction counts the distinct expected UTC hours covered by each field. The synthetic duplicate case now reports 25% missing, and both instant report entry points passed the archive-window regression. [F14/RESOLUTION.md](F14/RESOLUTION.md).

The approved F-15 ID correction uses one four- to six-digit rule across the workbook and archive readers, with exact ID matching in the instant report. The regression cases, full suite, generated help and SOP v5 checks passed. The calibrated PM2.5 statistics section names and cites the PurpleAir ALT-CF3 estimate. The note and links were verified in the knitted report and Pandoc output. [F15/RESOLUTION.md](F15/RESOLUTION.md).

The F-17 audit corrected implicit dependency calls in package code and three report templates. An installed-package probe reproduced the direct Qualtrics failure in a fresh session and reached the intercepted request after the correction. The archive, CSV, statistics and report probes, full suite, installation and build all passed on R 4.4.2. [F17/RESOLUTION.md](F17/RESOLUTION.md).

The approved minimum is R 4.4.2. The installed dependency graph satisfied 748 R and package version declarations. Installation and the full suite passed after adding the version floor to `DESCRIPTION`. [F17 minimum version verification](F17/RESOLUTION.md#declare-r-442-as-the-package-minimum).

The F-18 template change bundles all six templates and lets setup save a custom folder. The built package resolved all default files outside the checkout. Both analysis templates rendered through Pandoc in the installed-package smoke test, and the full suite passed. [F18/RESOLUTION.md](F18/RESOLUTION.md).

The F-19 offline tests exercised flat recipient arrays and responses reporting partial or complete rejections under HTTP 200. Both report workflows preserved their scratch logs on rejection and appended `SendReport` on full acceptance. [F19/RESOLUTION.md](F19/RESOLUTION.md).

Investigated all 31 R source files and cross-module consumers, exports, package metadata, the README and sole vignette, six report templates, 143 inventoried Rd pages with targeted comparisons, six existing test files (24 test blocks), 28 recorded fixtures, workbook/CSV schemas, configuration-variable names, relevant local history, downstream workflows and available scientific/API evidence. Both human reference documents were extracted and read. No database backend, standalone QAPP, CI/CD configuration or dependency lockfile was found in the investigated paths.

The principal artifact is [REPOSITORY_INVESTIGATION.md](REPOSITORY_INVESTIGATION.md). Detailed evidence is in the source/documentation/tests/interface appendices. [FINDINGS.md](FINDINGS.md) recorded 20 initially open finding groups; F-01 through F-03 were resolved within bounded scopes, including related F-03-A. F-04A records paths are resolved; F-04B remains open.

Most consequential findings: incompatible Qualtrics workbook headers; possible unresolved-monitor state erasure; failed PurpleAir downloads still logging completion; inconsistent explicit folder propagation; conflicting 75% completeness and 95% trend boundaries; and Clarity degrees-C data screened/displayed using degrees-F conventions. Additional issues include a PM2.5 averaging-period label, private-config-dependent download tests and incomplete multi-file Clarity retrieval. None has been reproduced by a new test in this step; no production fix was made.

## Step-1 execution evidence (historical)

[EXECUTION_LOG.md](EXECUTION_LOG.md) records commands, results and initial command failures. Read-only parsing of all 31 R files completed under R 4.4.2 with Rscript exit 0. All 42 declared R dependency entries (41 distinct packages) are installed locally. Startup emitted four locale warnings; R reports locale C. Runtime/package metadata, raw warnings and parse output are preserved alongside this report.

| Verification activity | Status |
| --- | --- |
| Repository investigation | Complete within disclosed inspection/access limits |
| Syntax parsing | 31 R files parsed, exit 0; no behavior evaluated |
| Baseline existing tests | Not run; outside requested step 1 |
| New tests and functional checks | None designed, implemented or run |
| Requirement/test traceability | Schema initialized only; no approved requirements/test mappings established |
| Requirement coverage / code coverage | Not measured |
| Package/build/report/integration checks | Not run |
| Mutation testing | Not performed |
| Scientific correctness / clean-environment reproducibility | Not verified |

## Uncertainty and remaining scope

The controlling approved SOP/QAPP and scientific handling policies remain unresolved. Explicit decisions are needed on units/calibration meanings, timezone/DST and aggregation boundaries, completeness with duplicates/gaps/partial deployments, anomaly thresholds and equality boundaries, and partial-success/report-sent state semantics. Some PDF mathematical glyphs were lost during extraction; document graphics/comments/revisions were not visually reviewed. Generated docs and Rd pages were inventoried and inspected selectively, not all read line by line. Current provider documentation is not a pinned June-2026/fixture-era contract; some full REST schemas could not be retrieved. No external downstream application checkout or real operational output validation was available.

During step 1, no production credentials were used to run workflows, no external state was modified, and no production source, existing tests, fixtures or configuration were edited. Initially untracked user inputs were preserved. Verification artifacts were the only additions in that phase.

The six protocol deliverables were initialized during step 1 and now also contain scoped F-01 through F-03/F-04A evidence. They do not claim complete requirements/test coverage or resolution of other specifications.

## F-01 approved correction and bounded verification

Decision: use canonical workbook headings as displayed in the supplied workbook and setup/check functions. The user confirmed this on 2026-12-10. Five header references across three readers in two R files were corrected; no legacy aliases were added. Requirement REQ-F01-001 and three traceability rows map to TC-F01-001/002/003 in `tests/testthat/test-Qualtrics_WorkbookHeaders.R`.

| Activity | Result |
| --- | --- |
| Existing suite baseline, before source/test edits | Two pre-existing private-file errors (F-16); nonblocked existing cases pass |
| Independent new XLSX regressions before fix | All three reproduce missing-heading errors |
| Same regressions after fix, run independently | Three pass, R exit 0 |
| Full suite after fix | Same two F-16 file-level errors; new and nonblocked existing cases pass; full suite is not green |
| Targeted mutation sensitivity | All five individual wrong-heading reversions detected by expected cases; no survivors in this bounded set |
| Package build from restored isolated source subset | R CMD build exit 0, vignette/manual generation disabled |
| Review / diff hygiene | Independent five-axis review finds no blocking issue; git diff --check passes |

Evidence and exact commands: [F01/RESOLUTION.md](F01/RESOLUTION.md), [EXECUTION_LOG.md](EXECUTION_LOG.md), and raw logs under `F01/`. Tests used real synthetic local workbooks and an isolated tracked-source copy excluding ignored private configuration. Known operational/service environment variables were unset by the runner. No live API, survey, email, database, report generation or production workbook write occurred.

The full-suite failures prevent downloader test blocks from running and remain separately tracked as F-16. Locale warnings and dependency-build-version warnings are recorded in the logs. The build covers the isolated source subset rather than full report/vignette assets. No full R CMD check, code/branch coverage percentage, live downstream application or older-R compatibility verification was performed. F-01 is resolved within the canonical-heading regression scope on this runtime; the package as a whole is not declared verified.

## F-02 example before the decision

The user requested a minimal example of F-02. The unmodified consolidation function returned NULL for one synthetic PurpleAir tracking issue, with no other flagged categories and an empty incoming list. This reproduced the in-memory symptom described by F-02. See [F02/EXAMPLE.md](F02/EXAMPLE.md) for exact input, command, original output and limitations. No production fix or formal regression was added until the user subsequently approved preservation.

## F-02 approved preservation correction

User decision: preserve the accumulated list when a category has no new issues. Baseline `923b0f70f57385a9c7757b0becafd0ae2bf08dae` includes the committed F-01 correction. The one-line F-02 fix makes the empty branch return `unresolvedList`; nonempty append behavior is retained. REQ-F02-001 maps to TC-F02-001 through TC-F02-005, five blocks / 11 assertions in `tests/testthat/test-Qualtrics_UnresolvedMonitor.R`.

| Activity | Result |
| --- | --- |
| Existing suite before F-02 | Same two F-16 private-file errors; other existing cases pass |
| Independent regressions before correction | Ten behavioral assertion failures; all-six append positive control passes |
| Independent regressions after correction | All five cases / 11 assertions pass, R exit 0 |
| Original minimal example rerun | One tracking issue retained, `is.null(result)` FALSE |
| Broader suite after correction | Same two F-16 errors; F-01/F-02 and nonblocked existing tests pass |
| Isolated mutation experiments | Both original-empty-return and replace-instead-of-append mutants detected by expected assertions |
| Restored isolated source build | R CMD build exit 0; vignettes/manual disabled |
| Independent review | No blocking correctness/readability/architecture/security/performance finding |

Commands and evidence: [F02/RESOLUTION.md](F02/RESOLUTION.md), phase logs, mutation CSV and restoration hashes. Expected records are independent synthetic examples; only the upstream clock is stubbed. No private configuration, live survey, monthly report or production CSV write was involved. Full-suite errors, warning limitations and subset-build scope remain explicit. No full R CMD check, code/branch coverage percentage or repository-wide scientific verification is claimed. F-02 is resolved for the approved preservation behavior on this runtime; other findings require their own decisions.

## F-03 approved incomplete-download and console behavior

User instruction: failed requests leave the month incomplete, do not record completion, and print an error. Baseline `3a0a2a53fbd85b16967c54346440fc24315bd69f` includes committed F-02. The download entry point now retains daily/hourly failure IDs, preserves existing partial/error exports, prints month/sensor/frequency context, and returns before completion append. Related pre-existing F-03-A invalid dplyr::nrow was reproduced, reported and corrected to base nrow so prior-log/retry paths work.

| Activity | Result |
| --- | --- |
| Existing baseline/full suite after change | Same two F-16 private-file errors; other nonblocked tests pass |
| Original-source new tests | Five invalid-nrow runtime errors, separate from F-03 semantic failure |
| After prerequisite correction, before completion fix | Ten reported behavioral assertion failures, reporting limit retained |
| New failure/retry/success tests after fix | Five cases / 41 assertions pass |
| Updated recorded fixture | Two blocks / 23 assertions pass; 16 exports retained, no completion row, contextual error printed |
| Mutation experiments | All four mutants detected by expected assertions, including suppressed console output |
| Documentation and build | Target Rd regenerated by roxygen; restored subset R CMD build exit 0 |
| Independent code/test review | No blocking issue across five review axes |

REQ-F03-001 maps to TC-F03-001 through TC-F03-006. The existing completed-despite-errors expectation was changed under explicit user authority, retaining its archive assertions. Unit tests mock external metadata/API/export boundaries, not the log/completion logic. Recorded integration uses strict offline HTTP fixtures with synthetic temporary DCF config for F-16 and explicit lubridate attachment for F-17; those findings remain open. Ordinary full-suite runs do not use those accommodations and remain blocked.

[F03/RESOLUTION.md](F03/RESOLUTION.md) and raw logs preserve commands, original/semantic defect distinction, a corrected test-order flaw, mutation restoration hashes and limitations. No production credentials, live service or historical user log repair was used. Empty histories remain errors under the existing helper. Entire-month retry preserves current export behavior. No full R CMD check, coverage percentage or live recovery guarantee is claimed. F-03 is resolved only within the approved behavior on this runtime.

## F-04 example before the records-folder decision

At the user's request, explicit records_folder B passed real validation but the actual reader selected A's sensor. The call stopped deliberately before any API/export. [F04/EXAMPLE.md](F04/EXAMPLE.md) preserves original output. No F-04 fix/regression had been added at that example stage.

## F-04A approved records-folder correction

The user approved adding downstream records_folder arguments with Sys.getenv("RECORDS_ROOT_FOLDER") as their omitted-argument default. Seven R files now pass selected workbooks through monitor/reference/co-location helpers, Clarity reference splitting, downloads, analysis loaders/renderer and instant reports. New parameters preserve old positional meanings; reports retain their existing records_root_folder public argument and pass it without mutating the process environment. Seven Rd pages were regenerated. Three legacy mock signatures accept forwarded arguments; their assertions are unchanged.

| Activity | Result |
| --- | --- |
| Existing suite baseline / after correction | Same two F-16 private-file errors; other nonblocked cases pass |
| New regressions against original copied source | Ten reported missing-argument/routing/state failures, cap retained |
| New regressions after correction | Eight cases / 44 assertions pass |
| Original A/B example rerun | B's sensor 555002 selected instead of A's 555001 |
| Recorded download integration | Both Clarity/PurpleAir workflows pass under documented synthetic setup |
| Isolated mutation sensitivity | All eight routing/state defects detected by expected core tests |
| Documentation / subset build | Seven target Rd pages regenerated; R CMD build exit 0 |
| Independent review | No blocking code/test issue across five review axes |

REQ-F04-001 maps to TC-F04-001 through TC-F04-008. [F04/RESOLUTION.md](F04/RESOLUTION.md), raw logs, mutation CSV and restoration hashes preserve methods/commands. Real A/B workbooks distinguish IDs/reference/co-location, real minimal archives exercise analysis metadata, and service/PDF boundaries are isolated. F-17's lubridate attachment is explicit; F-16 is accommodated only by temporary synthetic DCF config for recorded integration. Ordinary full-suite runs remain blocked. No live services, actual credentials/private config, production data write, full R CMD check or coverage percentage is claimed.

Report tests stop at the first metadata read; late reads are inspected but not executed, and PDFs are untested. Environment non-mutation is an inferred implementation invariant, not a new scientific policy. F-04A records-folder behavior is resolved within the approved scope. F-04B archive/upload/Qualtrics snapshot paths still use UPLOAD_ROOT_FOLDER inconsistently and await their own decision; no correction or verification of those paths is claimed.

## F-16 approved unused-configuration removal

Baseline `c023449204858105c76921b87f0d1d3101826376`; the user approved removing unused private-file reads. Both downloader test files now omit the env_path/envs assignments and associated comments. No production code, fixtures, credentials, assertions or dependencies changed.

The ordinary full-suite baseline in a fresh tracked-only source copy has exactly two read.dcf setup errors (exit 1). After deletion the same command passes the full suite (exit 0), including both recorded download workflows, without a private/synthetic DCF or an additional runner attachment of lubridate. Existing test/package setup still applies. Locale and dependency-build-version warnings remain. Independent review found no blocker. REQ-F16-001 maps to execution IDs TC-F16-001/002 for the existing fixture tests; no new test was added.

[F16/RESOLUTION.md](F16/RESOLUTION.md) records the command, raw logs, hashes and limits. F-16 is resolved for this setup behavior. F-17 remains an open namespace/runtime finding despite this passing run. No full R CMD check, new package build, coverage measurement, live-service operation or broader scientific verification was performed for this test-only deletion.

## F-05 approved Clarity Celsius correction

Baseline 26c4f52235772e2c78693d18d0452f3b9495a102 includes the user's F-16 commit. The user selected the Celsius alternative: Clarity values remain Celsius, the default spike cutoff becomes 60 degrees C (equivalent to 140 degrees F), and report labels state Celsius. Temperature plot limits now follow the data rather than inventing a Celsius range. The helper's explicit threshold contract and generated Rd specify Celsius. Other variable plot limits and provider/archive contracts are preserved.

| Activity | Result |
| --- | --- |
| Existing full-suite baseline | Pass, exit 0; existing warnings |
| New tests against original source | Four expected behavioral failures; no setup errors/skips |
| Corrected new tests | Four cases / ten assertions pass, exit 0 |
| Full suite after restoration | Pass, exit 0; template case executes without skip |
| Isolated mutations | All four detected by expected behavioral assertions |
| Documentation | One Rd page regenerated; tools::checkRd passes |
| Independent code/test review | No blocking finding across five axes |

REQ-F05-001 maps to TC-F05-001 through TC-F05-004. [F05/RESOLUTION.md](F05/RESOLUTION.md) records independent numeric oracles, actual template/ggplot construction, raw logs, exact mutation changes and SHA-256 restoration/file checks. The template-only case skips if repository source assets are absent in an installed/check layout; none of the executed source-copy cases skipped. No extra library attachment was added to mask F-17.

Verification is limited to helper behavior and actual plot construction, plus the existing offline suite. Full PDF/report rendering, installed-layout assets (F-18), broad scientific thresholds and namespace/runtime compatibility (F-17) remain unverified. No new package build, full R CMD check, coverage measurement, live API, private configuration or production-data write was performed. Existing R 4.4.2 locale/dependency-build warnings remain recorded. F-04B still awaits its separate decision.

## F-20 dated workflow verification

The existing suite passed at `c8f31cf`. The five date regression cases exposed the missing defaults and guards on that baseline. The corrected package passed all five cases, the full offline suite, and `R CMD build --no-build-vignettes --no-manual` under R 4.4.2. The regression for the selected Qualtrics snapshot detected a temporary reversion to today's date.

The suite command was `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy>`. The regression and mutation runs passed `Workflow_Dates` as the filter. The suite logs record locale, dependency and plotting warnings. The monthly fixture also exercises an existing question-description parsing warning.

The date regressions validate file selection with synthetic data, confirm log behavior with SMTP responses replayed offline, and check that missing instant-report archives stop processing before a provider request. This run did not measure coverage or exercise live APIs, SMTP delivery, or final PDF rendering. [Date resolution and command evidence](F20/RESOLUTION.md#select-report-and-download-dates).

## Workbook extent, upload roots, and hourly gaps

The baseline at `dd2bd86` passed the existing suite under R 4.4.2. The new regressions reproduced workbook row truncation, divergent Qualtrics roots, and flat runs that crossed a gap. A further sparse-workbook regression exposed the default type-inference limit after the row cap was lifted. Seven corrected cases and the full suite pass. [Baseline suite](review-fixes-baseline.log), [original regressions](review-fixes-before.log), [sparse case](F20/workbook-sparse-before.log), [focused checks](review-fixes-after.log), and [full suite](review-fixes-suite.log).

The suite command was `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy>`. The focused run included the new cases along with records-folder, Qualtrics header and distribution, and dated workflow tests. Four isolated mutations exposed the expected failures, and each scratch file was restored with a matching SHA-256 hash. Eleven help topics passed `tools::checkRd()`. `R CMD build --no-build-vignettes --no-manual` and a scratch installation passed. A clean session loaded that installation and inspected the six public upload-root signatures. [Mutation log](review-fixes-mutations.log), [documentation log](review-fixes-documentation.log), and [build and install log](review-fixes-build.log).

The workbook regressions use real scratch Excel files and temporary logs. Qualtrics calls were intercepted locally. Suite logs record existing locale, dependency, plotting, and question-parsing warnings.

## Test suite fixes at 3eb42ed

The original suite passed. Corrected assertions, case-local configuration and stronger download replays passed their checks. Five added or strengthened regression cases on the unchanged production source reported six assertions for incorrect timestamp localization, month-end filenames, the exclusive Clarity request boundary and unmatched reference handling. Three isolated mutations were detected. [Results and execution logs](TEST_SUITE/RESULTS.md)

## Clarity unlisted datasource handling

The approved Clarity change warns about unlisted datasource IDs and excludes their rows from archives. Two offline regressions verified the archive and completion outcome with zero reference matches and the reference helper's empty result. The full suite retains the five assertions for the three other production findings. [Scope and execution evidence](CLARITY_TRACKING/RESULTS.md)

## Download suite baseline

On 2026-12-12, the full existing suite at `c18f0a6` ran on Windows with R 4.4.2, testthat 3.2.3, lubridate 1.9.4, httptest2 1.2.2, and httr2 1.1.2. The command was `Rscript.exe --vanilla verification/F01/run_tests.R <isolated-source-copy>` with the existing local R package library. The copy contained the 262 tracked package paths selected from `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R`, `man`, `tests`, `inst`, and `data-raw`. The runner cleared provider and operational settings. Exit status 1 reproduced the five assertions from the preceding full suite. [Baseline log](TEST_SUITE/download-baseline.log)

| Finding | Requirement and existing regression | Observed failure |
| --- | --- | --- |
| ISSUE-01 | REQ-UT-002 / UT-002 requires preserving the instant when converting an explicit UTC timestamp for display. [Time helper case](../tests/testthat/test-Helper_Time.R#L47) | `2025-01-15T12:00:00Z` displays as `12:00:00-05:00` in New York, five hours later than the correct `07:00:00-05:00`. One failing assertion. |
| ISSUE-02 | REQ-UT-005 / UT-006 and UT-008 require the CSV name to span the first and last dates of the previous calendar month. [Clarity writers case](../tests/testthat/test-Download_HelperClarity.R#L1) · [PurpleAir writer case](../tests/testthat/test-Download_HelperPurpleAir.R#L1) | A March 31, 2024 run produces `NA-20240229` for sensor files and `NA-240229` for Clarity references. The expected prefixes are `20240201-20240229` and `240201-240229`. Two failing assertions. |
| ISSUE-04 | REQ-IT-003 / IT-004 requires the next UTC month start as the exclusive request end. [Request case](../tests/testthat/test-Download_Clarity.R#L83) · [Clarity API contract](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters) | The hourly and daily February 2024 requests both send `2024-02-29T23:59:59Z`. The exclusive end for the full calendar month is `2024-03-01T00:00:00Z`. Two failing assertions. |

The baseline used offline fixtures and mocks. The impact of the shortened request on Clarity's returned aggregates remains unverified. New coverage work paused at this baseline for the user's decision.

## Download corrections after approval

The user approved UTC parsing with output-only timezone conversion, previous-month archive filenames derived from shared UTC bounds, and the exclusive Clarity request end. The focused regression runs and full offline suite passed after the three corrections. [Commands and logs](TEST_SUITE/RESULTS.md#approved-download-corrections)

The first Black-box helper case added after these fixes exposed ISSUE-13. Both forms of the documented multiple-ID argument failed before HTTP. The user approved comma-separated serialization, and the focused regressions passed. Further unit tests passed for the actual Clarity single-device POST and PurpleAir historical query and parser. The status query test detected an isolated mutation that dropped an ID. [Focused results](TEST_SUITE/RESULTS.md#status-correction-and-further-download-helper-coverage) · [Mutation evidence](MUTATION_REPORT.md#purpleair-status-query)

The user approved rejecting empty Clarity reports and any observation without a datasource ID. The direct reference writer and historical downloads enforce the requirement. The monthly regression confirmed that invalid CSVs produce clear errors and leave the completion log intact. The PurpleAir month-boundary replay passed for early and late March reference dates. The full offline suite passed with the new cases and existing warnings. [Test results](TEST_SUITE/RESULTS.md#clarity-download-validation) · [Full run](TEST_SUITE/download-final-full.log)

The user confirmed that a valid partial Clarity report completes and that missing and unusual measurement values are retained for QA/QC. The monthly regression reloaded both the missing PM2.5 and negative NO₂ readings from the archive, checked the error file for the absent tracked sensor, and verified one completion entry. The full offline suite passed with existing warnings. [Partial report verification](TEST_SUITE/RESULTS.md#partial-clarity-download-and-qaqc-inputs)

### Download source coverage

On Windows with R 4.4.2, the installed-package coverage run used `covr::package_coverage(<isolated-source-copy>, type = "tests", quiet = TRUE)` and `covr::tally_coverage(..., by = "line")` with covr 3.6.4. The full suite exercised 635 of 668 instrumented lines across these six files. [Coverage log](TEST_SUITE/download-coverage.log)

| Source | Lines exercised | Instrumented lines |
| --- | ---: | ---: |
| `R/Download_Clarity.R` | 92 | 101 |
| `R/Download_PurpleAir.R` | 75 | 78 |
| `R/Download_HelperClarity.R` | 146 | 162 |
| `R/Download_HelperPurpleAir.R` | 95 | 98 |
| `R/Helper_Time.R` | 64 | 64 |
| `R/Helper_File.R` | 163 | 165 |

Engineering decisions for duplicate or mixed-ID legacy archive files and concurrent download runs remain in the test plan. [Unit open policies](../test-plan/UNIT_TEST_PLAN.md#6-air-quality-specific-verification) · [Integration open policies](../test-plan/INTEGRATION_TEST_PLAN.md#6-air-quality-risks-and-open-policies)

### Monthly download confirmation

The 2026-12-14 offline run verified that both downloaders wait for approval before saving an incomplete month and that later runs skip a month logged as complete. Tests covered declined and unattended attempts, accepted partial downloads, and Clarity acceptance after every report request failed. The offline suite and source build passed. Monthly Qualtrics integration cases and live provider calls were outside this verification. Reversing the answer checks in a disposable source copy caused both download test groups to fail. [Test results and scope](TEST_SUITE/RESULTS.md#confirmation-for-incomplete-downloads) · [Mutation results](MUTATION_REPORT.md#monthly-download-confirmation)

### Monthly download automation modes

Both entry points passed offline checks for automatic acceptance and rejection, explicit overrides, manual confirmation, invalid settings, and full downloads under `AUTO_REJECT`. The broader offline run, documentation checks, and source build passed. Reversing the `AUTO_REJECT` decision caused both download workflows to fail their expected archive and log assertions. [Test results and scope](TEST_SUITE/RESULTS.md#monthly-download-automation-modes) · [Mutation result](MUTATION_REPORT.md#monthly-download-automation-modes)
