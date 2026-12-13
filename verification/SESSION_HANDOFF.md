# Session handoff

Updated 2026-12-13 (America/New_York). The user paused testing until the next session. All numbered monthly cases have been run. MQ-U01 through MQ-U08, MQ-I01 through MQ-I14, and MQ-B01 through MQ-B03 passed offline. MQ-B04 rendered the May PDF and verified both June follow-up questions. Its active-tracker assertion failed because the report kept the resolved March row. The user deferred the MQ-F04 correction. [MQ-B04 evidence](TEST_SUITE/RESULTS.md#mq-b04-resolved-issues-leave-the-active-tracker) · [Confirmed finding](MONTHLY_QUALTRICS/MQ-F04.md) · [Decision](DECISION_LOG.md#monthly-qualtrics-integration-resumption)

## Start here

1. Read [AGENT.md](../AGENT.md), [TESTING_PROTOCOL.md sections 7 onward](../TESTING_PROTOCOL.md#7-implement-tests), and the [monthly procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md). The download work from the previous handoff is committed at `f5980bc`.
2. Check `human_doc/` and the existing decisions for the next case. Pause if a requirement is unclear or conflicting. Give a concrete example and describe the consequences of each choice before asking for a decision. Record each new finding, decision and its evidence in `verification/`. [Findings index](FINDINGS.md#monthly-qualtrics-survey-planning-findings) · [Pause guidance](../TESTING_PROTOCOL.md#what-to-explain-when-pausing)
3. Resume at [Monthly verification still pending](#monthly-verification-still-pending). Use the [recorded test results](TEST_SUITE/RESULTS.md) for the baseline and the [worktree and test commands](#worktree-and-test-commands) for scratch setup.

## Open monthly findings

| Finding | Evidence and remaining decision or check |
| --- | --- |
| [MQ-F02](MONTHLY_QUALTRICS/MQ-F02.md) | Source places `CreateSurvey` before activation and publication. Decide how a partial failure should resume and when the sender can proceed. |
| [MQ-F03](MONTHLY_QUALTRICS/MQ-F03.md) | Source shows different default hosts for question reads and writes. The replay modeled successful proxying. Confirm the intended template datacenter and live routing. |
| [MQ-F04](MONTHLY_QUALTRICS/MQ-F04.md) | MQ-B04 confirmed that the May report retains March marked `Yes` in the active tracker. The June question payloads included only the open April occurrence. The user deferred the tracker correction. |
| [MQ-F05](MONTHLY_QUALTRICS/MQ-F05.md) | The copy probe returned invisible `TRUE`. The help says `NULL`. Decide which return to support. |
| [MQ-F06](MONTHLY_QUALTRICS/MQ-F06.md) | **Need reverify.** The documented multipart upload passed offline. Confirm that the live API accepts the API-exported QSF, preserves the definition, and activates and publishes the new survey. |
| [MQ-F07](MONTHLY_QUALTRICS/MQ-F07.md) | Determine which component checks the successful template-update marker before creation and how it matches that marker to the intended month. |
| [MQ-F08](MONTHLY_QUALTRICS/MQ-F08.md) | The thrown-error test passed. Verify that a returned zero-row table raises an error without overwriting old exports or adding new retrieval markers. Identify the component that checks for a response before retrieval. |
| [MQ-F09](MONTHLY_QUALTRICS/MQ-F09.md) | **Need reverify.** The Qualtrics reference and example specify different distribution recipient fields. Confirm the accepted fields for a live whole-list send. |
| [MQ-F11](MONTHLY_QUALTRICS/MQ-F11.md) | MQ-I08, MQ-I10 through MQ-I14, MQ-B03 and MQ-B04 reproduced three warnings from parsing mixed question descriptions. Both real PDF renders completed. Review the warnings when findings review resumes. |

MQ-F01 is fixed and verified at the monthly roster and saved response readers. MQ-F02 is next in the findings review. MQ-F10 is closed by user decision. Automatic retrieval ends at the deadline, so the Multiple link may stay open. [One-analyst validation](MONTHLY_QUALTRICS/MQ-F01.md) · [Creation recovery](MONTHLY_QUALTRICS/MQ-F02.md) · [MQ-F10](MONTHLY_QUALTRICS/MQ-F10.md)

## Monthly verification still pending

1. Review the four planned integration mutations with the user before preparing or running them. The mutation plan starts with distribution host propagation (MQ-I04), then lists latest-response selection (MQ-I06), unresolved-row preservation (MQ-I10), and logging before email acceptance (MQ-I12). The monthly procedure requires a per-case go-ahead or explicit agreement for a combined run. [Mutation plan](MUTATION_REPORT.md#monthly-qualtrics-survey-mutations) · [Monthly procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test)
2. Review the full monthly suite under the same procedure. Keep MQ-B04 in the suite and record its tracker failure if reproduced. The numbered integration plan ends at MQ-I14. The zero-row export check stays with MQ-F08 for findings review. [MQ-B04 evidence](TEST_SUITE/RESULTS.md#mq-b04-resolved-issues-leave-the-active-tracker) · [MQ-F08](MONTHLY_QUALTRICS/MQ-F08.md)

MQ-B04 remains the regression for MQ-F04 when the correction is picked up. Its assertion requires the April row alone in the tracker and in both June follow-up questions. The local PDF rerun uses the MQ-I14 scratch toolchain and full temporary paths. The disposable TeX tree and MQ-B04 source copy were removed after the run. [MQ-B04 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b04-resolved-issues-leave-the-active-tracker) · [MQ-I14 toolchain evidence](TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally)

After the monthly section, the suite order is instant report, analysis, and Weekly Qualtrics Survey. For instant report, start with [UT-009 through UT-012](../test-plan/UNIT_TEST_PLAN.md#ut-009-archive-completeness-arithmetic), then [IT-007 through IT-008](../test-plan/INTEGRATION_TEST_PLAN.md#it-007-archive-data-to-instant-report-completeness). Use the approved UTC archive calendar for completeness and the selected report timezone for local grouping and query boundaries. [F-10 color rule](F10/RESOLUTION.md) · [F-13 timezone rule](REQUIREMENTS.md#req-f13-003-choose-a-report-timezone-and-convert-before-grouping) · [F-14 archive rule](F14/RESOLUTION.md)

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

Commit `b3116fa` contains the monthly tests and evidence through MQ-B04. MQ-B03 and MQ-B04 ran against `cd758fb` with their acceptance cases added from the worktree. Create a fresh temporary source copy from the current worktree for each approved run. Copy tracked package inputs under `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R`, `man`, `tests`, `inst`, and `data-raw` as applicable. Include the four replacement POST fixtures under `tests/testthat/fixtures/clarity-data-api.clarity.io/v2/` (`6b103d`, `885893`, `946c0d`, and `a502aa`) and the current polling fixtures. Use synthetic credentials, offline service mocks, and scratch output paths.

```powershell
git -c safe.directory=D:/R/RCommunityAirSensor status --short --branch
git -c safe.directory=D:/R/RCommunityAirSensor log -5 --oneline
# Set $nextSourceCopy to the temporary source tree and $nextTestFilter to the scoped test file filter.
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $nextSourceCopy $nextTestFilter
```

The [runner](F01/run_tests.R) clears provider credentials and operational roots. R is outside PATH in this environment. If library packages are unavailable, point `R_LIBS_USER` for the test process at the verified local library `C:/Users/ACCOUNT_NOSYSADMIN2/AppData/Local/R/win-library/4.4`. Record the actual R exit status alongside its warnings.

Earlier investigations and approvals are available in the [execution log](EXECUTION_LOG.md) and [decision log](DECISION_LOG.md).
