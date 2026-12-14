# Finding decisions and resolution evidence

Started: 2026-12-10 (America/New_York).

The user requested that findings be discussed one at a time: explain the discrepancy, obtain the user's decision, implement the chosen correction, and record evidence; alternatively record "need confirmation" or "decide later" when the user selects that disposition. This authorizes follow-up investigation and decision tracking. A proposed correction is not an accepted decision.

The original step-1 investigation remains historical evidence. Follow-up changes and checks will be linked here and reflected in FINDINGS.md and VERIFICATION_REPORT.md. Each correction must retain independently justified expectations; execution evidence is required before marking behavior verified. Unrelated findings remain open.

## Monthly Qualtrics suite sequence and integration pauses

On 2026-12-12 (America/New_York), the user confirmed that Monthly Qualtrics Survey moves up as the next section for test creation after the completed offline download section. Instant report, analysis, and Weekly Qualtrics Survey follow in their previous relative order. Finish monthly helper tests first. Before each monthly integration case, explain the API mocks and file access and pause for the user's go-ahead. [Protocol](../TESTING_PROTOCOL.md#13-execution-workflow) · [Monthly procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md)

The user also instructed that integration test expectations must start with the standalone requirements in `human_doc/`. Ask the user about any missing, unclear, or conflicting project behavior before setting the expected result or running the case. Record provider behavior the mock cannot establish as **Need reverify** in the relevant finding. [Protocol](../TESTING_PROTOCOL.md#13-execution-workflow)

The user clarified that each pause must provide enough context and a concrete example before asking for approval or a decision. Test pauses explain the intended behavior, mocks, file access, and pass criteria. Inconsistency pauses explain the evidence, expected and observed behavior where known, and consequences of the available choices. Label hypothetical examples explicitly. [Pause guidance](../TESTING_PROTOCOL.md#what-to-explain-when-pausing)

### Weekly Qualtrics suite next

On 2026-12-13, the user requested a final scan of the monthly tests and documentation and a handoff for the next session. Weekly Qualtrics Survey is the next suite. Instant report and analysis remain in the plan for later. Pending monthly replays and live checks carry forward with their existing scope and approval procedure. [Session handoff](SESSION_HANDOFF.md#start-here) · [Current sequence](../TESTING_PROTOCOL.md#13-execution-workflow)

## Monthly Qualtrics acceptance requirements

On 2026-12-12, the user requested both Black-box and White-box coverage and identified `human_doc/` as a source of standalone requirements. The user confirmed that the monthly workflow has one analyst for now. The original tracker rule called for removal of resolved rows. The subsequent tracker decision supersedes that rule. [Black-box cases](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#black-box-acceptance-cases) · [Tracker decision](#resolved-rows-in-the-monthly-issue-log)

### Resolved rows in the monthly issue log

On 2026-12-13, the user confirmed that `UnresolvedMonitor.csv` also serves as an issue log, so rows marked `Yes` may remain after the current-month report. The next survey continues to offer only open issues for follow-up. The May example in MQ-B04, with March marked resolved in the CSV and only April offered in June, meets this requirement. The user closed MQ-F04 as acceptable behavior. [Finding](MONTHLY_QUALTRICS/MQ-F04.md) · [Updated case](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b04-the-next-survey-offers-only-open-issues)

### Enforce the monthly one-analyst rule

On 2026-12-13, the user approved stopping with a clear error when the monthly workflow reads a file with two or more analysts. The monthly roster reader rejects multiple `Analyst` rows in `MainPersonnel.csv`. The saved response reader also rejects an export containing more than one distinct nonblank `RecipientEmail` so an older export cannot send multiple analysts' answers to the report. [MQ-F01](MONTHLY_QUALTRICS/MQ-F01.md)

## Template update and survey creation are separate

The user confirmed two distinct operations. The update workflow changes the template hosted in Qualtrics. The create workflow treats the hosted template as read-only, downloads its current QSF and uploads that definition as a new survey. A separate survey ID for each period keeps monthly or weekly responses from accumulating in the same survey. [MQ-I01 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i01-update-the-template-and-snapshot) · [MQ-I03 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i03-create-activate-and-publish-the-monthly-survey) · [Upload finding](MONTHLY_QUALTRICS/MQ-F06.md)

## Monthly Qualtrics workflow order and log gates

On 2026-12-12, the user confirmed that the separate operations have a required order for each month. First update the hosted template. After a successful update, download it and create the new survey. After creation, send that survey to the analyst. After sending and once the analyst has responded, retrieve the response and question descriptions. After retrieval, generate the report and send it. Logs coordinate the handoffs. Qualtrics response availability is an additional prerequisite for retrieval. [Requirements and gate evidence](REQUIREMENTS.md#monthly-qualtrics-stage-dependencies) · [Test plan](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#monthly-workflow-dependencies)

### Monthly template update required before creation

On 2026-12-13, the user confirmed that a new monthly survey needs at least one successful `UpdateMonthlyTemplate` entry in the selected calendar month. The creation entry point reads `QualtricsUpdateLog.csv` from the selected upload root before fetching the template. One or more qualifying rows permit the import. [Requirement](REQUIREMENTS.md#monthly-qualtrics-stage-dependencies) · [MQ-F07](MONTHLY_QUALTRICS/MQ-F07.md)

### Monthly creation completion after publication

On 2026-12-13, the user confirmed that `CreateSurvey` belongs at the end, after publication is confirmed. A per-month pending file preserves the imported survey ID while activation and publication are attempted. The workflow records completion only when the version response identifies that survey and reports it published. [MQ-F02](MONTHLY_QUALTRICS/MQ-F02.md) · [Qualtrics version response schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/create-survey-version-response/)

### Qualtrics default datacenter and weekly test evidence

On 2026-12-13, the user confirmed the USF default for Qualtrics and requested that API findings be recorded for the weekly tests. The question helpers use `https://usf.az1.qualtrics.com` by default. Monthly and weekly template updaters accept a `base_url` override and propagate it through their question reads and writes. The weekly test plans link to the shared API findings, response fixtures and live-verification limits. [MQ-F03](MONTHLY_QUALTRICS/MQ-F03.md) · [Weekly API evidence](EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing)

### Monthly snapshot helper return value

On 2026-12-13, the user confirmed that the monthly workflow does not use the snapshot helper's return value and requested documenting its existing `invisible(TRUE)` result on success. [MQ-F05](MONTHLY_QUALTRICS/MQ-F05.md) · [Package help](../man/copy_original_QAMonitorFile.Rd)

## MQ-F06 QSF file import

On 2026-12-12, the user approved updating the shared uploader to the current Qualtrics file-import API and asked to mark the finding **Need reverify**. The monthly and weekly callers use the same multipart helper. MQ-U01 and MQ-I03 passed offline. Live acceptance of the API-exported QSF, activation, and publication remain to be checked. [Finding](MONTHLY_QUALTRICS/MQ-F06.md) · [Test results](TEST_SUITE/RESULTS.md#monthly-qualtrics-create-request-contract)

On 2026-12-13, the user reaffirmed the current Import Survey API and asked to record the remaining provider check for later review. The findings register now includes MQ-F06 under **Live check needed**. [Live check needed](FINDINGS.md#live-check-needed)

## Monthly invitation and repeat submissions

On 2026-12-12, the user confirmed that the monthly email uses a Qualtrics **Multiple** link and that retrieval keeps only the latest submission for the month. Submissions can continue after the deadline. Automatic retrieval does not run again after the deadline, so responses submitted after retrieval do not enter the saved report inputs unless someone intervenes manually. [Retrieval case](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i06-retrieve-and-save-the-latest-response-per-analyst) · [Deadline decision](MONTHLY_QUALTRICS/MQ-F10.md)

The user confirmed that an accepted distribution request records `SendSurvey` without waiting for delivery. If Qualtrics returns HTTP 500 to the distribution request itself, leave `SendSurvey` absent so a later run can retry. MQ-I04 covers acceptance and MQ-I05 covers rejection. [Distribution case](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i04-distribute-the-logged-survey-to-the-analyst) · [HTTP 500 case](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i05-distribution-is-rejected)

On 2026-12-13, the user deferred live verification of the required recipient fields for a whole-list send. MQ-F09 is listed under **Live check needed** for their later review. [Live check needed](FINDINGS.md#live-check-needed) · [MQ-F09](MONTHLY_QUALTRICS/MQ-F09.md)

The user confirmed that the monthly export uses the standard `RecipientEmail` field and has no backup email column. Use `RecipientEmail` directly to identify the analyst in MQ-I06. [Retrieval case](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i06-retrieve-and-save-the-latest-response-per-analyst) · [Test results](TEST_SUITE/RESULTS.md#monthly-qualtrics-response-retrieval)

## Failed or unusable monthly response export

When retrieval asks for the latest response, a failed export or an export without a usable response must produce an error and leave no new `RetrieveResponse` or `RetrieveQuestionDesc` entries. Preserve both prior CSVs and their existing log entries if this happens during a re-fetch. MQ-I07 covers a thrown client error. [MQ-I07 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i07-retrieve-fails-before-exports)

On 2026-12-13, the user approved the monthly zero-row check and requested recording the equivalent empty-export case for the weekly suite. The check runs immediately after `fetch_survey()`, before reading the question map or writing either CSV or retrieval marker. [MQ-F08](MONTHLY_QUALTRICS/MQ-F08.md) · [Weekly empty-export case](../test-plan/INTEGRATION_TEST_PLAN.md#weekly-empty-response-export)

## Monthly template export naming

On 2026-12-13, the user chose to retain the existing monthly question-description parser and document how to name Qualtrics template tags and columns. The guide covers internal question IDs, report column labels, monitor and issue row formats, and warnings on valid mixed exports. This closes MQ-F11 as a documentation item. [Template naming guide](../human_doc/Qualtrics_Monthly_Template_Naming.md) · [MQ-F11](MONTHLY_QUALTRICS/MQ-F11.md)

## Monthly Qualtrics findings review checkpoint

On 2026-12-12, the user asked to start the next session by working through the Monthly Qualtrics Survey findings. At that checkpoint, the offline unit work and integration cases through MQ-I08 were complete for their recorded scope, and MQ-I09 was next after the planned findings review. [Monthly handoff evidence](SESSION_HANDOFF.md#monthly-findings-and-verification) · [Findings index](FINDINGS.md#monthly-qualtrics-survey-planning-findings)

## Monthly Qualtrics integration resumption

On 2026-12-13, the user approved MQ-I09 and deferred review of the findings. Continue recording new findings and pause on unclear or conflicting information. The per-case approval procedure still applies to the remaining integration and acceptance cases. [MQ-I09 result](TEST_SUITE/RESULTS.md#mq-i09-missing-historical-question-file) · [Pause procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test)

The user then approved the current-report case MQ-I10. The run passed for an explicitly open prior issue and one newly flagged health issue. [MQ-I10 result](TEST_SUITE/RESULTS.md#mq-i10-current-report-carries-issues-forward)

The user approved MQ-I11. The offline run verified the April report's SMTP2GO request, logging after acceptance and suppression of a repeat. [MQ-I11 result](TEST_SUITE/RESULTS.md#mq-i11-confirmed-email-submission-and-duplicate-suppression)

The user approved MQ-I12. The offline run verified that the partial rejection left April eligible for a retry and that both unaccepted attempts preserved the log and active tracker. [MQ-I12 result](TEST_SUITE/RESULTS.md#mq-i12-http-200-without-a-successful-email)

The user approved MQ-I13. The offline run verified that the renderer's error reached the caller before any attempt to submit email or record a send. [MQ-I13 result](TEST_SUITE/RESULTS.md#mq-i13-render-failure-stops-email-submission)

The user approved MQ-I14 with the displayed device IDs and site codes as the PDF text checks. The installed package rendered the expected April PDF offline. [MQ-I14 result](TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally)

The user approved the first acceptance case, MQ-B01. The replay verified that the May review invitation names May and references the May survey. [MQ-B01 result](TEST_SUITE/RESULTS.md#mq-b01-the-monthly-invitation-identifies-the-review-cycle)

The user approved MQ-B02 and asked to check existing logs and ask about requirements that remain unclear before making assumptions. The replay verified that both public devices appeared once at the shared site in both workbook variants. [MQ-B02 result](TEST_SUITE/RESULTS.md#mq-b02-the-purpleair-checklist-covers-each-eligible-device)

The user approved MQ-B03. The May replay verified that the resolved March issue retained its note and that both April issues kept their individual open dispositions and notes. [MQ-B03 result](TEST_SUITE/RESULTS.md#mq-b03-report-data-associates-a-resolved-repeat-issue-with-its-note)

The user approved MQ-B04. The run found March marked `Yes` in the active tracker after the May PDF rendered. Both June follow-up questions contained only April. The original tracker assertion treated the March row as a discrepancy. [MQ-B04 result](TEST_SUITE/RESULTS.md#mq-b04-resolved-issues-leave-the-active-tracker) · [Finding](MONTHLY_QUALTRICS/MQ-F04.md)

On 2026-12-13, the user deferred the MQ-F04 correction and asked to record the original MQ-B04 failure while testing continued. The later findings review accepted the observed tracker behavior. [Monthly test procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#order-and-pause-before-each-integration-test) · [Tracker decision](#resolved-rows-in-the-monthly-issue-log)

## Discussion queue

| Finding | Discussion / decision status | Implementation and evidence |
| --- | --- | --- |
| F-01: workbook header capitalization | Resolved for approved canonical-header interface | Five references corrected; three regressions pass; five heading mutations detected; isolated build passes; full suite retains F-16 blockers |
| F-02: unresolved-monitor state erasure | Resolved for approved preservation rule | One-line correction; five regression cases / 11 assertions pass; two mutations detected; example retains the issue; isolated build passes |
| F-03: partial PurpleAir downloads marked complete | Resolved for approved incomplete/no-completion-log/console-error rule | Five new cases pass; recorded fixture passes with synthetic setup; four mutations detected; build passes; prerequisite nrow defect fixed |
| F-04A: records-folder propagation | Resolved within approved records scope | Seven source files updated; 8 cases / 44 assertions pass; 8 mutants detected; both recorded workflows and build pass |
| F-04B: archive/upload-folder propagation | One upload root per workflow is approved and implemented. | Creation, distribution, and template updates route through the supplied root. The F-20 report and archive paths already use it. [Resolution](F04/RESOLUTION.md#f-04b-upload-root-propagation) |
| F-05: Clarity temperature units | Resolved within approved Clarity Celsius scope | Cutoff 60 degrees C; Celsius label; temperature axis follows data; 4 cases / 10 assertions and full suite pass; 4 mutants detected |
| F-06: Clarity humidity spike threshold | Resolved within the approved field scope | Default and override verified, two isolated mutations detected, full suite passes. [F06/RESOLUTION.md](F06/RESOLUTION.md) |
| F-07: Clarity historical report downloads | Resolved within the approved first-file policy | Both helpers print the guide, warn on extra URLs and raise contextual errors. [F07/RESOLUTION.md](F07/RESOLUTION.md) |
| F-08: Qualtrics distribution host | Resolved within the send workflows | One host is used for mailing lists, contacts and distributions, with USF as the default. [F08/RESOLUTION.md](F08/RESOLUTION.md) |
| F-09: setup environment file and SMTP sender | Resolved within approved setup behavior | Preserves existing settings, confirms replacements, and prompts for the sender. [F09/RESOLUTION.md](F09/RESOLUTION.md) |
| F-10: exactly 75% completeness | Resolved for both instant reports | Missing-only cells are yellow at 75% and red below it. [F10/RESOLUTION.md](F10/RESOLUTION.md) |
| F-11: anomaly rules | Resolved in SOP v4 | Records the inclusive 95% trend cutoff, the flat-run duration, and the PM2.5 spike units. [F11/RESOLUTION.md](F11/RESOLUTION.md) |
| F-12: averaging-period labels | Resolved within the approved plot scope | PM2.5 plots label the 24-hour reference, and the NO2 template arguments say hourly. [F12/RESOLUTION.md](F12/RESOLUTION.md) |
| F-13: analytical reporting policies | Resolved for the approved cutoff, plot range, report timezone and reference monitor policies. | [Resolution](F13/RESOLUTION.md) |
| F-14: completeness and hourly observations | Gaps split flat runs. Full-calendar-month completeness remains the approved measure for now. | [Resolution](F14/RESOLUTION.md) |
| F-15: PurpleAir identifiers and analysis fields | The 4–6 digit ID rule and the Calibrated label with an ALT-CF3 source note are approved and implemented. | [Resolution](F15/RESOLUTION.md) and [discussion](F15/DISCUSSION.md) |
| F-16: unused private test configuration | Resolved within test-setup scope | Both unused reads removed; full suite passes without private DCF, with existing warnings |
| F-17: dependency lookup and minimum R version | Dependency lookup corrected and verified. R 4.4.2 is the approved package minimum. | [Resolution](F17/RESOLUTION.md) and [decision note](<../human_doc/CoAirSensor minimum R version.txt>) |
| F-18: installed-package assets and documentation | The template changes are verified. Documentation and comments are deferred until testing is complete. | [Template resolution](F18/RESOLUTION.md) and [README discussion](F18/DISCUSSION.md#installation-and-first-run-documentation) |
| F-19: SMTP2GO requests and responses | Flat recipient arrays and HTTP 200 processing failure handling are implemented and verified. | [Resolution](F19/RESOLUTION.md) and [discussion](F19/DISCUSSION.md) |
| F-20: report workflow behavior | Workbook readers reach the last populated row. Asterisks flag abnormal answers and Appendix B continues to sample randomly. | [Resolution](F20/RESOLUTION.md) |

"Awaiting user decision" means no disposition has been selected. "Need confirmation" and "decide later" will be used only when the user chooses those states. An accepted correction may remain "verification pending" until relevant checks execute successfully; this is distinct from a resolved scientific specification.

## Download suite decisions on 2026-12-12

| Decision | Approved behavior and evidence |
| --- | --- |
| ISSUE-01 / REQ-UT-002 | Parse and process download timestamps in UTC and apply the requested zone for output while preserving the instant. The time regressions cover both occurrences of a repeated local hour. [Time regressions](TEST_SUITE/RESULTS.md#approved-download-corrections) |
| ISSUE-02 and ISSUE-04 / REQ-UT-005 and REQ-IT-003 | Derive filename dates from the previous UTC calendar month and use the start of the next month as the exclusive Clarity endpoint. The workflow regressions cover the UTC query bounds and archive dates. [Approved corrections](TEST_SUITE/RESULTS.md#approved-download-corrections) · [Leap-month replay](TEST_SUITE/RESULTS.md#clarity-download-validation) |
| ISSUE-13 / REQ-UT-007 | Serialize PurpleAir status IDs as one comma-separated `show_only` value. Numeric vectors, character vectors and the prejoined instant report input all pass. [Status verification](TEST_SUITE/RESULTS.md#status-correction-and-further-download-helper-coverage) |
| ISSUE-03 / REQ-UT-018 and REQ-IT-005 | Empty Clarity downloads and rows without a usable `datasourceId` raise a clear error. Direct reference writes validate the same inputs. A valid partial Clarity report can complete, preserving unusual measurements and missing values for QA/QC and writing an error CSV for a tracked sensor with zero rows. [Invalid report regression](TEST_SUITE/RESULTS.md#clarity-download-validation) · [Partial report regression](TEST_SUITE/RESULTS.md#partial-clarity-download-and-qaqc-inputs) |

## Open decisions for later sessions

| Area | Decision to discuss | Source |
| --- | --- | --- |
| Legacy archives | Define how readers handle header-only files, files containing multiple datasource IDs, or multiple files for the same sensor, month and frequency. | [REQ-UT-018](../test-plan/UNIT_TEST_PLAN.md#6-air-quality-specific-verification) |
| Provider responses | Define handling of invalid or ambiguous provider timestamps and incompatible history field and row lengths. | [REQ-UT-016](../test-plan/UNIT_TEST_PLAN.md#6-air-quality-specific-verification) |
| Download recovery | Define automatic retry and backoff, cleanup or replacement of partial files, concurrent writers for a month, and expected behavior for pagination and other provider schema versions. | [REQ-IT-006](../test-plan/INTEGRATION_TEST_PLAN.md#6-air-quality-risks-and-open-policies) |
| QA/QC and scientific policy | Define how QA/QC flags or counts non-finite and negative readings beyond approved rules, compares provider calibrations, handles provisional flags and quantiles, and accounts for commissioning or downtime in completeness. | [REQ-UT-017](../test-plan/UNIT_TEST_PLAN.md#6-air-quality-specific-verification) · [REQ-IT-007](../test-plan/INTEGRATION_TEST_PLAN.md#6-air-quality-risks-and-open-policies) |
| Weekly Qualtrics retrieval | Decide how long the credentials and base URL set by a retrieval call should persist in the R session. | [ISSUE-05](../test-plan/TESTING_ISSUES.md#issue-05-weekly-qualtrics-retrieval-changes-session-configuration) |
| Qualtrics link expiry | Choose the expiry date when the following calendar month lacks the current day. | [ISSUE-10](../test-plan/TESTING_ISSUES.md#issue-10-qualtrics-link-expiry-can-be-missing-at-month-end) |
| Release documentation | F-18 installation and first-run documentation remains deferred until testing is complete. | [F-18 discussion](F18/DISCUSSION.md#installation-and-first-run-documentation) |

## Remaining F-20, F-04B and F-14 questions

The December 12 review ran `Rscript.exe --vanilla verification/check_remaining_findings.R <isolated-source-copy>` on R 4.4.2 with archived source and bundled templates from `dd2bd86`. The probe uses temporary workbooks and logs, captures the proposed Qualtrics update locally, and evaluates the Appendix B sampling expressions. Its assertions reproduce the original behavior. [Probe](check_remaining_findings.R) and [output](remaining-findings-probe.log).

- **F-20 workbook capacity.** A workbook with headings on row 2 and 99 valid data rows passed schema validation. Four readers returned only the first 98 records. The monitor, reference station and host on Excel row 101 were omitted. The proposed correction is to read the populated rows beneath the existing headers. [Records readers](../R/Helper_File.R#L75) and [snapshot readers](../R/Qualtrics_Helper_Secondary.R#L58).
- **F-20 normal-answer configuration.** Configuring `Cable loose` as `NotNormalAnswer` added zero unresolved entries for that response. Adding a literal asterisk to the answer produced one `HealthFail` entry. Decide whether the asterisk remains the rule or an explicit configured answer should also flag a response. [Follow-up helper](../R/Qualtrics_Helper_Secondary.R#L369).
- **F-20 Appendix B.** Both instant-report templates sampled different five-row sets from identical input under two RNG states. SOP v5 calls for five random rows per sensor. The open decision is whether an archived report rerun should show the same random sample. [Clarity template](../inst/report-templates/Report_ClarityTemplate.Rmd#L304) and [PurpleAir template](../inst/report-templates/Report_PurpleAirTemplate.Rmd#L260).
- **F-04B upload roots.** With `UPLOAD_ROOT_FOLDER` pointing to A and `log_root_folder` pointing to B, the weekly template update prepared a question using A's sensor 555901 and wrote its update log in B. B's own monitor was 555902. Decide whether survey creation, sending, and template updates should accept one explicit upload root through their downstream operations. [Weekly template updater](../R/Qualtrics_Weekly_UpdateTemplateSurvey.R#L45) and [choice builder](../R/Qualtrics_Helper_LogicAndFlow.R#L106).
- **F-14 hourly continuity.** Both malfunction helpers flagged equal readings at 00:00 and 13:00 as a 13-hour run, while listing the 12 intervening hours as missing. Decide whether gaps split a run under the approved threshold of more than 12 elapsed hours. [Clarity helper](../R/Report_HelperClarity.R#L148) and [PurpleAir helper](../R/Report_HelperPurpleAir.R#L149).
- **F-14 part-month deployment.** A complete set of 360 hours from April 16 through April 30 reports 50% missing against the current 720-hour denominator. Passing the known 360-hour window to the counting helpers produces `Full`. The workbook schema has no deployment start or end fields. Decide whether to retain calendar-month coverage or use a separately recorded active window where available. [Archive completeness](../R/Report_HelperCompleteness.R) and [workbook schema](../R/setupFolderStructure.R#L271).

## Approved F-20, F-04B and F-14 decisions

- **F-20.** Read through the last populated row. A literal asterisk in an answer is the intended abnormal marker, so `NotNormalAnswer` is not part of classification. Appendix B continues to pick up to five random rows per sensor from the archive on each run. [Resolution](F20/RESOLUTION.md#workbook-extent-and-report-rules).
- **F-04B.** Use one upload root for local reads and writes throughout a workflow. The weekly updater accepts the existing `log_root_folder` as the default for `upload_root_folder`. The source tracking workbook remains under the separately configured records root. [Resolution](F04/RESOLUTION.md#f-04b-upload-root-propagation).
- **F-14.** Split repeated-value runs when a timestamp gap exceeds one hour. A run still needs to span strictly more than 12 elapsed hours by default. Evaluate archived completeness against the whole calendar month, including a month when a monitor was deployed partway through. [Resolution](F14/RESOLUTION.md#split-prolonged-runs-at-hourly-gaps).

## F-01: workbook header capitalization

Evidence: `setup_excel_file()` and `check_excel_file()` in `R/setupFolderStructure.R` define the same headings as the supplied workbook. Three Qualtrics readers ask for differently capitalized headings:

| Workbook/setup heading | Heading requested by a Qualtrics reader |
| --- | --- |
| Data Sharing Setting | Data sharing setting |
| Location Short Code | Location short code |
| Short Code | Short code |
| Host Contact Person | Host contact person |

Affected symbols: `read_monitor_info_from_monitor_tracking(type = "Qualtrics")` in `R/Helper_File.R`; `get_monitor_sites()` and `get_weekly_personnel_list()` in `R/Qualtrics_Helper_Secondary.R`. R column-name lookup is case-sensitive. A workbook matching setup/validation can therefore be incompatible with those readers. Monthly snapshots are copied without renaming their headings.

Decision: use the current workbook/setup headings as the canonical contract and correct these readers to match. No legacy aliases were requested.

User decision (2026-12-10): "Right, lets use the canonical workbooko heading (the full capitalized one)." Interpreted in the context of the four displayed headings: `Data Sharing Setting`, `Location Short Code`, `Short Code`, `Host Contact Person` (title case, not uppercase letters throughout).

Implementation: five incorrect header references replaced across `R/Helper_File.R` and `R/Qualtrics_Helper_Secondary.R`. No alias handling or workbook migration added. Three independent real-XLSX regression cases were added in `tests/testthat/test-Qualtrics_WorkbookHeaders.R`, covering the three readers and concrete device/site/contact association.

Evidence so far: [F01/baseline-suite.log](F01/baseline-suite.log) records the pre-change existing suite; its two downloader-file errors reproduce the separate F-16 private-config dependency. [F01/regression-before.log](F01/regression-before.log) records three missing-heading failures against original source. [F01/regression-after.log](F01/regression-after.log) records the same three cases passing after correction (R exit 0). [F01/after-suite.log](F01/after-suite.log) records the broader post-change suite, with the same two F-16 errors. No private configuration was copied or accessed by these runs.

Final result: all five individual heading reversions were detected by the expected regression, the isolated source was restored, and `R CMD build --no-build-vignettes --no-manual` passed. Independent five-axis code/test review found no blocking issue. Full evidence and commands: [F01/RESOLUTION.md](F01/RESOLUTION.md). F-01 is **resolved within the approved canonical-header interface**; broader live-survey correctness and legacy variants are not verified. Other findings remain undecided.

## F-02: unresolved-monitor state erasure

The consolidation helper is documented to append newly flagged issues to an existing unresolved-monitor list (`R/Qualtrics_Helper_Secondary.R`, `concentrate_unresolved_monitor_qualtrics`). It processes six categories: tracking, maintenance and data follow-up, separately for PurpleAir and Clarity.

Before correction, line 427 returned NULL for a category with no flagged rows. Lines 441-447 assigned each category's return value back into the accumulated list, so an empty later category could replace prior unresolved issues with NULL. The monthly report writes the consolidated result to `UnresolvedMonitor.csv` (`R/Qualtrics_Monthly_GenerateReport.R:225-231`). Initially identified statically, the in-memory symptom was reproduced before the decision: one tracking issue and no other issues returned NULL. See [F02/EXAMPLE.md](F02/EXAMPLE.md) and its original script/raw output. At that example stage no production fix or formal F-02 regression had been added. No monthly report or production CSV write has been executed for this finding.

Approved rule: a category with no new issues leaves the accumulated unresolved list unchanged. Categories containing issues append them, preserving records already carried forward. This does not settle duplicate-issue or resolution-status policy.

User decision (2026-12-10): "Ahh... okay, fix it to preserve the accumulated list". This separately authorizes the bounded F-02 correction and relevant verification.

Implementation: the empty-category branch returns `unresolvedList`. Five test blocks / 11 assertions verify exact prior-record/schema preservation and append behavior through all six categories. The original example now returns its one tracking record. Both isolated mutations are detected by behavioral assertions; fixed source restoration is hash-confirmed. The isolated package build passes. The broader suite retains the same two F-16 private-file errors, so no full-suite success is claimed. Independent code/test review found no blocking issue. F-02 is **resolved within the approved accumulation-preservation scope**. Evidence: [F02/RESOLUTION.md](F02/RESOLUTION.md).

## F-03: failed PurpleAir downloads can suppress retries

Before correction, `save_purpleAir_to_csv()` converted individual history-request errors to NULL using `purrr::possibly` (baseline `R/Download_PurpleAir.R:129-155`). `save_aq_to_csv()` wrote an error-message CSV for NULL (`R/Download_HelperPurpleAir.R:264-267`). The entry point nevertheless appended `COMPLETED` (baseline `:164-172`), and a later invocation exited when any log entry existed for that month (`:110-112`). This could suppress normal retry despite unsuccessful required requests.

Approved rule: failed requests prevent completion from being recorded, allowing a later retry; print a contextual error to the console. Preserve existing batch continuation/partial exports and retry the whole month when rerun. A genuinely successful empty-history acceptance policy remains separate: the current helper raises errors for empty histories, and its classification is unchanged.

User decision (2026-12-10): "Yep, leaving the month incomplete, and dont record the month as completed in the logs. Print out an error message to the console."

Implemented failure detection for daily and hourly requests, a contextual console summary, and return before completion append. Related F-03-A invalid `dplyr::nrow()` was reported and corrected to base nrow as a necessary prerequisite for prior-log/retry behavior. Five new cases / 41 assertions pass; the updated recorded fixture passes its two blocks / 23 assertions, retaining 16 exports and withholding completion. Four isolated mutations are detected and the build passes. The ordinary full suite retains two F-16 errors. Existing private config/namespace assumptions were accommodated only explicitly in temporary fixture execution, not fixed. Full evidence: [F03/RESOLUTION.md](F03/RESOLUTION.md). F-03 is **resolved within this approved scope**; no historical user log was modified.

## F-04: explicit folder arguments do not consistently reach readers

Downloads validate their supplied `records_folder`, but metadata helpers instead read `RECORDS_ROOT_FOLDER` from the environment. Instant reports handle records-root overrides but their archive loaders use `UPLOAD_ROOT_FOLDER` rather than the supplied output/archive root. Monthly Qualtrics concentration also uses helper-default roots. Baseline evidence and call-chain references are in FINDINGS.md / SOURCE_WORKFLOWS.md.

Example: a caller supplies records folder B while the environment points to A. Validation can check B, yet the actual metadata read comes from A. This can mix datasets or fail even though the supplied folder is valid.

At the user's request, this was executed with two synthetic workbooks: A contains 555001, B contains 555002. With RECORDS_ROOT_FOLDER=A and explicit records_folder=B, the real workbook validation passes for B but the real metadata reader selects 555001. A local boundary wrapper stops before any API/sensor export. [F04/EXAMPLE.md](F04/EXAMPLE.md) records script, command and output. This confirms the records-folder branch; no F-04 fix or formal regression was added, and other root-propagation paths were not executed.

User decision (2026-12-10): "Ah... okey, right, add records_folder argument for downstream functions, and make it default to RECORDS_ROOT_FOLDER when the argument isnt used".

Approved F-04A scope: add records_folder to metadata/reference readers and propagate it through records-workbook call chains. The default is Sys.getenv("RECORDS_ROOT_FOLDER") when the argument is omitted. New parameters are appended to preserve existing positional calls. Existing report entry points retain their records_root_folder public name and pass its value explicitly. Reports no longer need temporary global environment changes for metadata.

Implemented in seven R files and seven regenerated Rd pages. Three old mock signatures accept forwarded arguments; assertions/expectations remain unchanged. Eight new cases / 44 assertions pass, covering explicit/default folders, nested reference/co-location, positional filtering, downloads, analyses, report first reads and environment state. Both recorded download workflows pass with explicit synthetic F-16/F-17 accommodations; the ordinary full suite retains its two F-16 errors. Eight isolated routing/state mutants are detected, source restoration is hash-confirmed and the subset build passes. The original example now selects B's 555002. [F04/RESOLUTION.md](F04/RESOLUTION.md) records scope and evidence. F-04A is **resolved within the approved records-folder behavior**; full PDF paths and late report reads remain unexecuted.

The separate archive/upload-folder/Qualtrics snapshot part of F-04 uses UPLOAD_ROOT_FOLDER and remains F-04B, awaiting a decision. It is not changed under the records_folder instruction.

## F-16: unused private-file reads in download tests

After the user asked about the connected F-16 errors, investigation confirmed that both tests assigned env_path/envs but never used their values. The ignored `.RExtEnvTest` was unavailable in a clean tracked copy, causing two read.dcf setup errors before workflow assertions ran. The tests already supply dummy keys and offline HTTP fixtures.

User decision (2026-12-10): "Yup, if its unused, just remove it."

Removed only the unused reads, their comments and blank lines from both tests. Full-suite baseline: two setup errors, exit 1. After removal: all suite tests pass, exit 0, with existing warnings and the ignored file absent. No new configuration, test or dependency was added. [F16/RESOLUTION.md](F16/RESOLUTION.md) preserves evidence. Status: **resolved within the test-setup scope**. F-17 remains separately open; F-04B is still awaiting a decision.

## F-05: Clarity temperature units

The user requested continuation to F-05. Rechecked the current public provider dictionary and the complete temperature report path: Clarity Celsius values reach the helper and plot without conversion, while the helper uses 140 and the plot labels Fahrenheit. The draft describes 140 degrees F, equivalent to 60 degrees C. [F05/DISCUSSION.md](F05/DISCUSSION.md) records source references, numeric implications, alternatives and the separate fixed-plot-range limitation.

Status: **awaiting user decision** on the intended cutoff and reporting units. No correction or new test is approved/implemented. Neither "need confirmation" nor "decide later" has been chosen by the user.

User decision: "Ah... okey. Keep everything in Celsius for consistency". This selects the offered Clarity Celsius alternative with the equivalent 60 degrees C cutoff, explicit Celsius threshold documentation and Celsius labels. Data-driven limits will preserve temperature readings without inventing a numeric Celsius display cutoff. This is the discussed Clarity scope; no conversion of PurpleAir input/archive contracts is inferred. Status: **approved; verification pending**. The prior discussion paragraph records the earlier pending state.

Implemented the default/unit contract, Celsius label and temperature limits derived from data. One Rd page regenerated; existing expectations and provider/archive values unchanged. Four new cases / ten assertions pass, all four targeted mutations are detected, restored-source hashes match and the full suite passes with existing warnings. [F05/RESOLUTION.md](F05/RESOLUTION.md) records commands, evidence and limits. Current status: **resolved within the approved Clarity Celsius scope**. No full report/PDF, installed-layout asset fix or broader scientific correctness is claimed.

## F-06 Clarity humidity spike threshold

The Clarity report's `relHumidInternal1HourMean.raw` field used the generic cutoff of 100 because the helper searched the field name for `humidity`. The documented humidity default is 101% RH, and the helper flags values strictly above the applicable threshold. A synthetic execution confirmed the additional outliers and showed that the Clarity field also bypassed an explicit humidity threshold. [F06/DISCUSSION.md](F06/DISCUSSION.md).

User decision (2026-12-11): "Yep, apply the fix to the helper to recognize that col as Humidity". This approves recognizing the report's `relHumidInternal1HourMean.raw` field so the helper uses its humidity threshold.

The helper recognizes the exact column name case-insensitively. The new regressions cover the default and explicit cutoffs and existing behavior for other humidity names and unclassified fields. Three cases and four assertions pass. Both isolated mutations were detected, and the full suite passes. [F06/RESOLUTION.md](F06/RESOLUTION.md).

## F-07 Clarity historical report downloads

Both Clarity historical retrieval helpers read the first URL. Clarity's request guide says to retrieve every file URL, while the polling guide describes one URL today and multiple files as a possibility. A mocked run showed the first-file behavior in both helpers, the `EmptyData` result rejected by the downstream row binder, and the generic error after poll exhaustion. [F07/DISCUSSION.md](F07/DISCUSSION.md).

On 2026-12-11 the user confirmed that retrieving the first file is intended and asked for a polling-guide note, a warning for extra URLs, and clear retrieval errors. The implementation uses that policy for both helpers. A monthly regression confirmed that provider failure leaves the completion log intact and a later invocation can retry. [F07/RESOLUTION.md](F07/RESOLUTION.md).

## F-08 Qualtrics distribution host

The distribution helper used a literal USF URL even when supplied with another `base_url`. The offline example captured identical destination URLs with the default, a CA1 override, and a CA1 environment setting. The monthly and weekly senders and weekly reminder also used default hosts when creating lists, adding contacts and distributing surveys. [F08/DISCUSSION.md](F08/DISCUSSION.md).

On 2026-12-11 the user approved using `base_url` in the helper and downstream calls, with USF as the default. The weekly survey, monthly survey and reminder senders now use the selected host for all three requests. The reminder's response lookup was corrected to select log rows for the current week, allowing that entry point to reach the send code. [F08/RESOLUTION.md](F08/RESOLUTION.md).

## F-09 Setup configuration preservation and SMTP sender

A temporary rerun of the setup helper replaced the synthetic environment file with the current run's options, removing skipped or unrelated settings including the SMTP sender address. The SMTP section prompted only for the API key. Email-enabled reports can use a sender supplied as an argument or obtained from `SMTP_SENDER`. [F09/DISCUSSION.md](F09/DISCUSSION.md).

The user approved asking before replacing an existing value and leaving declined and unrelated settings alone. Setup now also collects the SMTP sender address and explains how to create an SMTP2GO API key and verify a sender. Replacement prompts identify keys. Generated defaults fill missing keys, and only accepted folder paths are provisioned. [F09/RESOLUTION.md](F09/RESOLUTION.md).

## F-10 Exactly 75% completeness

The SOP's yellow range includes an incomplete record with exactly 75% completeness when missing data is the only issue. The original Clarity and PurpleAir templates applied both yellow and red to 25% missing, with red applied last. A synthetic run of both templates' table styling confirmed red at equality in the recent and archived tables. [F10/DISCUSSION.md](F10/DISCUSSION.md).

The user approved the SOP boundary. Both templates now use yellow for missing-only summaries at 75% completeness or above and red for missing-only summaries below 75%. Combined issue summaries, including missing timestamps followed by a duplicate-timestamp warning, are red. [F10/RESOLUTION.md](F10/RESOLUTION.md).

## F-11 Anomaly rules

The UTF-8 draft extraction confirmed that the paper says at least 95% of total readings, consistent with the current trend comparison. SOP v3 says more than 95%. The draft defines a flat-run threshold of strictly more than 12 hours, excludes humidity from that check, and specifies the PM2.5 threshold in µg/m³. Both helpers were exercised with synthetic data. [F11/DISCUSSION.md](F11/DISCUSSION.md).

On 2026-12-11 the user approved recording the inclusive trend rule, 12-hour threshold and microgram units in SOP v4. The new version documents the existing automated checks for both providers and has a change record. `AGENT.md` records the SOP versioning procedure. [F11/RESOLUTION.md](F11/RESOLUTION.md).

## F-12 Averaging-period labels

EPA defines the 35 µg/m³ PM2.5 level using a 24-hour averaging period. The original daily and hourly PM2.5 plot examples attached “Hourly standard” to the 35 line. The original NO2 template labeled two one-hour fields as daily in an unused table argument. [F12/DISCUSSION.md](F12/DISCUSSION.md).

The user approved correcting both labels and keeping the 35 line on all affected PM2.5 plots with a 24-hour reference-only note. The four plot builders now share that caption from the annotation helper. [F12/RESOLUTION.md](F12/RESOLUTION.md).
