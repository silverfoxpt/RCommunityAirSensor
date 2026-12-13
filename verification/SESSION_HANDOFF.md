# Session handoff

Updated 2026-12-13 (America/New_York). **Resume Monthly Qualtrics testing at MQ-I11 after case review.** The user approved MQ-I09 and MQ-I10, deferred findings review, and asked to continue recording findings and pause on unclear or conflicting information. The download test section is complete for the agreed offline scope. After the monthly section, the test-suite order is instant report, analysis, and Weekly Qualtrics Survey. [Resumption decision](DECISION_LOG.md#monthly-qualtrics-integration-resumption) · [Verification report](VERIFICATION_REPORT.md#monthly-qualtrics-findings-review-checkpoint)

## Start here

1. Read [AGENT.md](../AGENT.md), [TESTING_PROTOCOL.md sections 7 onward](../TESTING_PROTOCOL.md#7-implement-tests), and the [monthly procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md). The download work from the previous handoff is committed at `f5980bc`.
2. Check `human_doc/` and the existing decisions for the next case. Pause if a requirement is unclear or conflicting. Give a concrete example and describe the consequences of each choice before asking for a decision. Record each new finding, decision and its evidence in `verification/`. [Findings index](FINDINGS.md#monthly-qualtrics-survey-planning-findings) · [Pause guidance](../TESTING_PROTOCOL.md#what-to-explain-when-pausing)
3. The offline monthly unit baseline and MQ-U01 through MQ-U08 passed, including the scoped rerun of the updated QSF helper. MQ-I01 through MQ-I10 passed. MQ-I08 verified the April historical report handoff. MQ-I09 verified the missing-input error before rendering or submission. MQ-I10 verified the current-month tracker update and PDF-only logging behavior. [Monthly unit evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-survey-unit-run) · [Historical report evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-historical-report) · [MQ-I10 evidence](TEST_SUITE/RESULTS.md#mq-i10-current-report-carries-issues-forward)

## Open monthly findings

| Finding | Evidence and remaining decision or check |
| --- | --- |
| [MQ-F02](MONTHLY_QUALTRICS/MQ-F02.md) | Source places `CreateSurvey` before activation and publication. Decide how a partial failure should resume and when the sender can proceed. |
| [MQ-F03](MONTHLY_QUALTRICS/MQ-F03.md) | Source shows different default hosts for question reads and writes. The replay modeled successful proxying. Confirm the intended template datacenter and live routing. |
| [MQ-F04](MONTHLY_QUALTRICS/MQ-F04.md) | The user approved removal of resolved rows. Source review found those rows can remain in the active tracker. Confirm with MQ-B04. Treatment of unanswered statuses and repeated new flags remains open. |
| [MQ-F05](MONTHLY_QUALTRICS/MQ-F05.md) | The copy probe returned invisible `TRUE`. The help says `NULL`. Decide which return to support. |
| [MQ-F06](MONTHLY_QUALTRICS/MQ-F06.md) | **Need reverify.** The documented multipart upload passed offline. Confirm that the live API accepts the API-exported QSF, preserves the definition, and activates and publishes the new survey. |
| [MQ-F07](MONTHLY_QUALTRICS/MQ-F07.md) | Determine which component checks the successful template-update marker before creation and how it matches that marker to the intended month. |
| [MQ-F08](MONTHLY_QUALTRICS/MQ-F08.md) | The thrown-error test passed. Verify that a returned zero-row table raises an error without overwriting old exports or adding new retrieval markers. Identify the component that checks for a response before retrieval. |
| [MQ-F09](MONTHLY_QUALTRICS/MQ-F09.md) | **Need reverify.** The Qualtrics reference and example specify different distribution recipient fields. Confirm the accepted fields for a live whole-list send. |
| [MQ-F11](MONTHLY_QUALTRICS/MQ-F11.md) | MQ-I08 and MQ-I10 reproduced three warnings from parsing metadata, monitor descriptions, and follow-up descriptions together. The report and tracker checks passed. Review the warnings and decide their disposition. |

MQ-F01 is settled for the one-analyst workflow, using `RecipientEmail` and the latest submission. MQ-F10 is closed by user decision. Automatic retrieval ends at the deadline, so the Multiple link may stay open. [Analyst scope](MONTHLY_QUALTRICS/MQ-F01.md) · [Retrieval and deadline decision](DECISION_LOG.md#monthly-invitation-and-repeat-submissions) · [MQ-F10](MONTHLY_QUALTRICS/MQ-F10.md)

## Monthly tests still pending

The next case is MQ-I11, where a confirmed report submission adds one `SendReport` entry and a repeat exits before rendering or sending. MQ-I11 through MQ-I14 and MQ-B01 through MQ-B04 remain pending. Integration mutations and the full mixed monthly suite also remain pending. Describe each case with a concrete example, API mocks, file boundaries, and pass criteria. Wait for the user's go-ahead before preparing or executing it. [Remaining integration cases](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i11-confirmed-email-submission-and-duplicate-suppression) · [Black-box cases](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#black-box-acceptance-cases) · [Mutation plan](MUTATION_REPORT.md#monthly-qualtrics-survey-mutations)

For the later instant-report section, start with [UT-009 through UT-012](../test-plan/UNIT_TEST_PLAN.md#ut-009-archive-completeness-arithmetic) and [IT-007 through IT-008](../test-plan/INTEGRATION_TEST_PLAN.md#it-007-archive-data-to-instant-report-completeness). Use the approved UTC archive calendar for completeness and the selected report timezone for local grouping and query boundaries. [F-10 color rule](F10/RESOLUTION.md) · [F-13 timezone rule](REQUIREMENTS.md#req-f13-003-choose-a-report-timezone-and-convert-before-grouping) · [F-14 archive rule](F14/RESOLUTION.md)

## Download verification

| Check | Latest result |
| --- | --- |
| Full ordinary testthat suite | Exit 0 on Windows with R 4.4.2. Existing locale, dependency and suite warnings are recorded. [Final full run](TEST_SUITE/download-clarity-partial-full.log) |
| Helper and monthly workflow cases | UTC instant preservation, both CSV date styles, Clarity and PurpleAir request boundaries, status and history parsing, offline archive contents, and completion behavior for invalid and valid partial responses passed. [Results and commands](TEST_SUITE/RESULTS.md#approved-download-corrections) · [Case requirements](TEST_DESIGN.md#download-cases) · [Traceability](TRACEABILITY.csv) |
| Installed-package line coverage | 635 of 668 instrumented lines across both download files, both provider helpers, and the shared time and file helpers. [Coverage report](VERIFICATION_REPORT.md#download-source-coverage) |
| Regression sensitivity | Isolated mutations dropped a PurpleAir status ID, checked only the first Clarity datasource ID, and clamped negative NO₂. The intended assertions caught all three, and the scratch sources were restored. [Mutation report](MUTATION_REPORT.md#purpleair-status-query) |

The approved download behavior includes a clear error for empty Clarity reports or rows lacking a usable `datasourceId`. A valid partial Clarity report archives the available readings, preserves missing and unusual values for QA/QC, writes an error CSV for a tracked sensor with no readings, and records the month complete. The approved PurpleAir request-failure behavior leaves the month eligible to retry. [Download decisions](DECISION_LOG.md#download-suite-decisions-on-2026-12-12) · [PurpleAir failure policy](F03/RESOLUTION.md)

## Open decisions

The discussion queue covers legacy archive files with mixed or repeated IDs, malformed provider payloads, retry and concurrent-writer policies, and downstream QA/QC rules beyond the approved cases. It also records weekly Qualtrics session configuration and month-end link expiry for their later sections. [Open decisions](DECISION_LOG.md#open-decisions-for-later-sessions)

## Worktree and test commands

The download handoff was saved at `c18f0a6` with the verified download code, tests, documents and logs in the worktree. The next commit, `f5980bc`, includes those changes and the four replacement Clarity POST fixtures.

Commit `a1f7997` contains the monthly tests through MQ-I09, the QSF import correction, and the associated verification notes. MQ-I10 was verified against that source with its case added in the worktree. Create a fresh temporary source copy from the current worktree for each approved run. Copy tracked package inputs under `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R`, `man`, `tests`, `inst`, and `data-raw` as applicable. Include the four replacement POST fixtures under `tests/testthat/fixtures/clarity-data-api.clarity.io/v2/` (`6b103d`, `885893`, `946c0d`, and `a502aa`) and the current polling fixtures. Use synthetic credentials, offline service mocks, and scratch output paths.

```powershell
git -c safe.directory=D:/R/RCommunityAirSensor status --short --branch
git -c safe.directory=D:/R/RCommunityAirSensor log -5 --oneline
# Set $nextSourceCopy to the temporary source tree and $nextTestFilter to the scoped test file filter.
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $nextSourceCopy $nextTestFilter
```

The [runner](F01/run_tests.R) clears provider credentials and operational roots. R is outside PATH in this environment. If library packages are unavailable, point `R_LIBS_USER` for the test process at the verified local library `C:/Users/ACCOUNT_NOSYSADMIN2/AppData/Local/R/win-library/4.4`. Record the actual R exit status alongside its warnings.

Earlier investigations and approvals are available in the [execution log](EXECUTION_LOG.md) and [decision log](DECISION_LOG.md).
