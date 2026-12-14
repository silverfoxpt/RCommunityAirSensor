# Session handoff

Updated 2026-12-13 (America/New_York). **Start the Weekly Qualtrics Survey suite next.** The final monthly scan used `dev` at `f53b16c`. All 45 selected offline unit cases passed, with 175 assertions, and the package source built successfully. The earlier integration evidence and pending reruns are recorded below. [Sequence decision](DECISION_LOG.md#weekly-qualtrics-suite-next) · [Final monthly scan](TEST_SUITE/RESULTS.md#monthly-qualtrics-final-scan)

## Start here

1. Read [AGENT.md](../AGENT.md) and the [testing protocol](../TESTING_PROTOCOL.md#13-execution-workflow). Start with a fresh offline baseline of the relevant shared Qualtrics helpers, then review the weekly workflow entry points for template update, creation, sending, reminders, retrieval, and reporting. The weekly workflow cases are planned under [IT-010 through IT-013](../test-plan/INTEGRATION_TEST_PLAN.md#it-010-qualtrics-retrieval-to-report-inputs). Use [UT-014 through UT-021](../test-plan/UNIT_TEST_PLAN.md#ut-014-smtp-payload-and-response) for helper coverage.
2. Check the standalone material in [`human_doc/`](../human_doc/) and the existing decisions before setting weekly expectations. The monthly template naming guide describes the monthly export contract. Establish the weekly period, roster and recipient rules, creation prerequisites, and cutoff from weekly evidence or the user's decisions. Explain unresolved behavior with a concrete example and record the decision before changing code or writing an assertion. [Pause guidance](../TESTING_PROTOCOL.md#what-to-explain-when-pausing) · [Requirements](REQUIREMENTS.md)
3. Reuse the [shared API evidence](EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing) and [scratch runner](#worktree-and-test-commands). Keep the existing weekly host, selected-root, and report-send regressions as baseline coverage. Files that mix helper and workflow tests can be split into case-only files in a disposable source copy. [Host tests](../tests/testthat/test-Qualtrics_DistributionHost.R) · [Workflow file tests](../tests/testthat/test-Qualtrics_WorkflowFiles.R) · [Report send tests](../tests/testthat/test-Qualtrics_ReportSendLog.R)

## Weekly cases to carry forward

| Area | Starting point |
| --- | --- |
| Template and creation | The shared matrix helper and QSF importer can reuse the monthly request fixtures. Check the weekly updater's selected host and upload root. Confirm the weekly template prerequisite, retry policy, and when `CreateSurvey` may be logged before adopting the monthly rules. [Shared API evidence](EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing) · [Monthly publication rule](MONTHLY_QUALTRICS/MQ-F02.md) · [Monthly update prerequisite](MONTHLY_QUALTRICS/MQ-F07.md) |
| Invitations and reminders | Retain the default and alternate host regressions. Review weekly recipients, link type, and expiry independently. The month-end expiry case still needs a rule. The user will review the live whole-list recipient fields later. [Host behavior](F08/RESOLUTION.md) · [Expiry issue](../test-plan/TESTING_ISSUES.md#issue-10-qualtrics-link-expiry-can-be-missing-at-month-end) · [Live check needed](FINDINGS.md#live-check-needed) |
| Retrieval and reports | Use more than one recipient to exercise the weekly latest-response rule. Test a zero-row re-fetch with both prior CSVs and the weekly log seeded, then a valid retry. Review credential persistence separately. Reuse the established SMTP2GO acceptance and rendering fixtures for weekly report submission. [Empty-export case](../test-plan/INTEGRATION_TEST_PLAN.md#weekly-empty-response-export) · [Credential issue](../test-plan/TESTING_ISSUES.md#issue-05-weekly-qualtrics-retrieval-changes-session-configuration) · [Email acceptance rules](REQUIREMENTS.md#req-f20-001-log-accepted-report-email-submissions-only) |

## Monthly findings and verification

All 18 numbered monthly integration and acceptance cases have test locations and traceability. The original offline runs passed MQ-I01 through MQ-I14 and MQ-B01 through MQ-B03. MQ-B04 rendered the May PDF and both June follow-up questions contained only the open April issue. Its original tracker assertion rejected the retained March resolution. The user then accepted that row as part of the issue log, and the revised assertion was separately checked against the recorded rows. [Original workflow results](TEST_SUITE/RESULTS.md#monthly-qualtrics-template-integration) · [MQ-B04 assertion check](TEST_SUITE/RESULTS.md#mq-b04-revised-tracker-assertion) · [Traceability](TRACEABILITY.csv)

MQ-F01, MQ-F02, MQ-F03, MQ-F07 and MQ-F08 have unit-verified corrections. MQ-F04 is closed as acceptable issue-log behavior. MQ-F05 documents the snapshot helper's invisible `TRUE`. MQ-F10 uses the retrieval schedule for its deadline. MQ-F11 is closed with a naming guide and the known mixed-description warnings are documented. [Findings index](FINDINGS.md#monthly-qualtrics-survey-planning-findings) · [Template naming guide](../human_doc/Qualtrics_Monthly_Template_Naming.md)

The final scan also aligned the two monthly template-update help topics with their observed `invisible(TRUE)` success returns. [Help verification](TEST_SUITE/RESULTS.md#monthly-qualtrics-final-scan)

## Monthly verification still pending

1. The full mixed monthly rerun still needs the per-case approvals in the monthly plan. Prioritize MQ-I03 after the update and publication gates changed, and MQ-B04 after the issue-log assertion changed. The MQ-I01 replay accepts both the original proxy host and USF. Use the unit result as evidence for consistent routing and confirm the default host explicitly when reviewing a routing replay. [Monthly procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test) · [Routing unit evidence](TEST_SUITE/RESULTS.md#mq-f03-qualtrics-question-routing)
2. The four planned integration mutations are pending review. They cover distribution host propagation (MQ-I04), latest-response selection (MQ-I06), unresolved-row preservation (MQ-I10), and premature send logging (MQ-I12). [Mutation plan](MUTATION_REPORT.md#monthly-qualtrics-survey-mutations)
3. MQ-F06 and MQ-F09 are deferred live checks. Under MQ-F08, the zero-row guard passed offline unit tests. Confirming the live client's empty-export behavior and the scheduler's upstream response-availability check is still pending. [Live check needed](FINDINGS.md#live-check-needed) · [MQ-F08 follow-up](MONTHLY_QUALTRICS/MQ-F08.md)

The MQ-B04 PDF rerun uses the MQ-I14 scratch toolchain and full temporary paths. The original scratch TeX tree was removed at the end of its run. [MQ-B04 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b04-the-next-survey-offers-only-open-issues) · [MQ-I14 toolchain setup](TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally)

## Later report suites

Instant report and analysis follow the weekly suite. For instant report, start with [UT-009 through UT-012](../test-plan/UNIT_TEST_PLAN.md#ut-009-archive-completeness-arithmetic), then [IT-007 through IT-008](../test-plan/INTEGRATION_TEST_PLAN.md#it-007-archive-data-to-instant-report-completeness). Use the approved UTC archive calendar for completeness and the selected report timezone for local grouping and query boundaries. [F-10 color rule](F10/RESOLUTION.md) · [F-13 timezone rule](REQUIREMENTS.md#req-f13-003-choose-a-report-timezone-and-convert-before-grouping) · [F-14 archive rule](F14/RESOLUTION.md)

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
