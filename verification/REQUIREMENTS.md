# Requirements evidence intake

Initial scope: step 1 only, 2026-12-10. The discovery index below preserves that investigation. Following the user's request for individual decisions and fixes, approved F-01 through F-03, F-04A records-folder, F-05 Celsius and F-16 test-setup requirements are recorded below. F-04B archive/upload-root behavior and other findings remain unresolved. The implementation is not treated as the authority.

| Area | Evidence available | Open authority/interpretation |
| --- | --- | --- |
| Monthly acquisition and archive integrity | SOP; draft; download/Rd interfaces; provider time/data contracts; recorded histories; filename/log consumers | Partial-success semantics, retry/deduplication, complete-vs-available sensor population, ID contracts and explicit-root precedence |
| Metadata and host/sensor association | Setup/check schema; packaged workbook headers; reader ranges; survey joins | Incompatible capitalization; row limits; uniqueness/cardinality; snapshot compatibility |
| Measurement meaning | Provider dictionaries; raw/value/ALT field mappings; report axes; SOP/draft thresholds | Clarity C versus report F, PM unit typo in SOP, calibration equivalence, humidity detection, physical extremes/negative values |
| Temporal meaning | `Helper_Time`, provider contracts, archive naming, analytic timezone use, existing time tests | UTC versus fixed UTC-05 versus civil time/DST, daily alignment, inclusive/exclusive endpoint translation, irregular or duplicate timestamps |
| Scientific QA flags/completeness | SOP paragraph references and draft equations in DOCUMENTATION_EVIDENCE.md; scientific helpers and executable template predicates | Exactly 75% completeness; >95 versus >=95 trend; denominator; repeated-run duration/continuity; humidity inclusion; partial deployment |
| Analysis and reporting | Six templates, analytical helper docs and consumers, EPA averaging-period reference | Undocumented common 500 exclusion; fixed plot limits; raw-reference inclusion; PM/NO2 labeling; guide-line meaning; random sample reproducibility |
| Survey state and reporting | Qualtrics interfaces, import/log schemas, unresolved-monitor carry-forward, report writes | Empty-category state erasure, response consolidation, sent-versus-rendered log action, transaction/retry behavior |
| Environment and supported deployment | DESCRIPTION, build rules, namespace, setup helper, installed versions, local history | Approved minimum R, missing explicit dependency imports, private test-file dependency, repository-relative templates, absent lockfile/CI |

Evidence locations: [REPOSITORY_INVESTIGATION.md](REPOSITORY_INVESTIGATION.md), [DOCUMENTATION_EVIDENCE.md](DOCUMENTATION_EVIDENCE.md), [EXTERNAL_INTERFACES.md](EXTERNAL_INTERFACES.md), [SOURCE_WORKFLOWS.md](SOURCE_WORKFLOWS.md), [TESTS_CONFIGURATION_DATA.md](TESTS_CONFIGURATION_DATA.md). Discrepancies have stable finding IDs in [FINDINGS.md](FINDINGS.md).

No controlling signed QAPP, approved SOP effective date/supersession, approved correction specification, or separate downstream application contract was found. The two human documents were untracked at the initial investigation; their hashes are recorded in DOCUMENTATION_EVIDENCE.md. Neither generated Rd pages nor existing passing-output assumptions can resolve these authority gaps. No questions were silently answered from current implementation behavior.

## Monthly Qualtrics Survey workflow contracts

The documented package interfaces and SOP establish these requirements for the indicated scope. Case IDs map to the [monthly procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md) and [traceability matrix](TRACEABILITY.csv). Execution is pending.

| Requirement | Expected behavior and authority |
| --- | --- |
| REQ-MQ-001 | **Verified documented contract.** Snapshot the source records workbook under the selected upload root by month. Populate the template from the selected question list and public monitor data, carry forward open issues to the follow-up questions, preserve existing answers, and log a completed update. No completion entry follows an API error. [Updater help](../man/qualtrics_update_monthly_template_survey.Rd) · [Question help](../man/update_list_unresolved_monitor_qualtrics.Rd) · [SOP v5](../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) |
| REQ-MQ-002 | **Verified user-confirmed workflow and documented contract.** Download the current hosted template as QSF and import that definition as a new survey for the month. Preserve the downloaded questions and settings. Activate the survey, confirm its publication, then record its ID with `CreateSurvey`. A retry after a known import uses the pending survey ID. A later call for the same successfully created month skips creation. The separate template-update workflow owns changes to the hosted template. [User clarification](DECISION_LOG.md#template-update-and-survey-creation-are-separate) · [Completion decision](DECISION_LOG.md#monthly-creation-completion-after-publication) · [Create help](../man/qualtrics_create_monthly_survey.Rd) |
| REQ-MQ-003 | **User-confirmed requirements and documented contract.** Send the selected month's survey to the analyst with a Multiple link. Record `SendSurvey` when Qualtrics accepts the distribution request. Skip a repeat after the month's marker exists. If Qualtrics returns HTTP 500 to the request, leave `SendSurvey` absent so a later run can retry. Host selection follows REQ-F08-001. [Send help](../man/qualtrics_send_monthly_survey.Rd) · [User decision](DECISION_LOG.md#monthly-invitation-and-repeat-submissions) |
| REQ-IT-004 | **User-confirmed requirement and documented contract.** Identify the analyst by `RecipientEmail` and save their latest monthly submission available at retrieval, using the recorded response time. Save the corresponding question descriptions and same month's file pointers. Automatic retrieval ends at the deadline. Later submissions leave the saved report inputs unchanged unless someone intervenes manually. A provider error or unusable export, including a response table with zero rows, must surface as an error and preserve prior files and log entries, with no new retrieval markers. The criteria for particular malformed export shapes and tied response times remain open. [User decision](DECISION_LOG.md#monthly-invitation-and-repeat-submissions) · [Failure decision](DECISION_LOG.md#failed-or-unusable-monthly-response-export) · [Retrieval help](../man/qualtrics_retrieve_monthly_response.Rd) |
| REQ-MQ-004 | **Verified documented contract and user-confirmed scope.** Associate the one analyst's archived response and question metadata with the dated monitor snapshot. Pass the selected month, monitor answers, prior-issue resolutions and notes to the monthly report. Reject monthly input with two or more analysts and identify the offending file in the error. [Collector help](../man/qualtrics_concentrate_monthly_data_from_responses.Rd) · [User decision](DECISION_LOG.md#enforce-the-monthly-one-analyst-rule) |
| REQ-MQ-005 | **Verified standalone requirement.** The current month's survey invitation identifies that month and links to its survey. The review in the first week concerns the previous month's measurements. [SOP F1c v5, Procedure](../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) |
| REQ-MQ-006 | **Verified standalone requirement.** The PurpleAir checklist covers each PurpleAir II at a public network site, using its 4-to-6-digit sensor index. [SOP F1c v5, section B](../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) |
| REQ-MQ-007 | **Verified standalone requirement.** Previous flagged issues are available for review. The analyst records a resolution for each occurrence, marks earlier occurrences of the same unresolved problem resolved, and adds notes even for a resolved issue. Report-data association follows the documented collector interface. [SOP F1c v5, section D](../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) · [Collector help](../man/qualtrics_concentrate_monthly_data_from_responses.Rd) |
| REQ-MQ-008 | **Verified user decision.** `UnresolvedMonitor.csv` can retain rows marked resolved as part of the issue log. Keep open issues in the tracker and show only open issues in the next monthly survey's follow-up questions. Historical reports continue to follow REQ-F20-002. [User decision](DECISION_LOG.md#resolved-rows-in-the-monthly-issue-log) |
| REQ-MQ-009 | **Verified user decision.** Workflows are separate operations with required handoffs for one monthly cycle. Before a new survey import, require at least one `UpdateMonthlyTemplate` entry in the calendar month selected by `current_date` in the selected upload root's update log. Creation precedes distribution, and distribution plus at least one response precedes retrieval. Saved retrieval data precedes report generation and a generated report precedes report submission. [Workflow decision](DECISION_LOG.md#monthly-qualtrics-workflow-order-and-log-gates) · [Template update prerequisite](DECISION_LOG.md#monthly-template-update-required-before-creation) |
| REQ-MQ-010 | **Verified user decision and API contract.** Qualtrics question requests default to `https://usf.az1.qualtrics.com`. All reads and writes in a template update use the selected HTTPS origin, including when the caller overrides it. [User decision](DECISION_LOG.md#qualtrics-default-datacenter-and-weekly-test-evidence) · [Datacenter contract](https://developer-docs.qualtrics.com/docs/public-api/instructions/base-url-and-datacenter-ids/) |

### Monthly Qualtrics stage dependencies

The table maps the user-confirmed order to the existing log actions. The intended prerequisites describe the monthly workflow across entry points. The implementation column records the checks visible in this repository.

| Stage | Required handoff | Current package behavior |
| --- | --- | --- |
| Update hosted template | Successful question updates and workbook snapshot. Record `UpdateMonthlyTemplate` in `CSV/Exports/QualtricsUpdateLog.csv` for the cycle. | The update writes the action with the actual update date. MQ-I01 and MQ-I02 covered successful and failed updates. [Updater](../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L195) · [Integration evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-template-integration) |
| Create monthly survey | Require at least one successful monthly template update for the target calendar month before downloading the QSF and importing a new survey. The monthly log supplies the `CreateSurvey` ID for distribution after activation and confirmed publication. | The create entry point checks `QualtricsUpdateLog.csv` under the selected root before a new import and errors before Qualtrics requests when the prerequisite is missing. It reuses any pending imported ID to finish activation and publication. [Update gate finding](MONTHLY_QUALTRICS/MQ-F07.md) · [Publication finding](MONTHLY_QUALTRICS/MQ-F02.md) |
| Send new survey | Read the selected month's created survey ID and submit a Qualtrics distribution to the analyst with a Multiple link. Record `SendSurvey` on acceptance. Keep a later run eligible after an HTTP 500. | The send entry point checks for `CreateSurvey` and skips an existing `SendSurvey` for the same month. Offline cases cover acceptance and HTTP 500. [Sender](../R/Qualtrics_Monthly_SendSurvey.R#L85) · [MQ-I04 and MQ-I05 evidence](TEST_SUITE/RESULTS.md#monthly-qualtrics-distribution) |
| Retrieve survey response | Wait for `SendSurvey` and at least one analyst response. Save the latest submission and its question descriptions and record `RetrieveResponse` and `RetrieveQuestionDesc`. Surface export failures and unusable results as errors without appending either marker. The schedule ends automatic retrieval at the deadline. | The retrieval entry point checks the send marker, calls Qualtrics, and rejects a zero-row export before writing. MQ-I07 verified preservation when the client raises an error, and MQ-F08-U01 verified the zero-row case at the client boundary. The upstream availability gate still needs verification. [Response gate finding](MONTHLY_QUALTRICS/MQ-F08.md) · [Deadline decision](MONTHLY_QUALTRICS/MQ-F10.md) |
| Generate and send the report | Read the month's saved response, question descriptions and matching snapshot. Generate the report, then submit it for email in the full workflow. Record `SendReport` on confirmed provider acceptance. | Report input selection checks the monthly retrieval pointers and completed send. The report renders before email submission. The documented PDF-only mode remains available. [Input selector](../R/Qualtrics_Helper_Secondary.R#L542) · [Report workflow](../R/Qualtrics_Monthly_GenerateReport.R#L193) · [Send decision](F20/RESOLUTION.md) |

## REQ-F01-001: canonical workbook headers

Source and confidence: **Verified requirement authority** for this bounded interface decision, based on the user's explicit choice on 2026-12-10 in [DECISION_LOG.md](DECISION_LOG.md), corroborated by the supplied workbook and `setup_excel_file()` / `check_excel_file()`. This classification means the requirement has an authoritative source; behavior is verified only to the executed scope documented in the F-01 evidence.

The three Qualtrics readers must accept the canonical headings `Data Sharing Setting`, `Location Short Code`, `Short Code`, and `Host Contact Person` where applicable, and return the documented normalized fields without losing device/site/contact association. The approved spelling is title case as shown. Legacy capitalization aliases are outside this decision.

Implementation: `read_monitor_info_from_monitor_tracking(type = "Qualtrics")` in `R/Helper_File.R`; `get_monitor_sites()` and `get_weekly_personnel_list()` in `R/Qualtrics_Helper_Secondary.R`. Tests: TC-F01-001, TC-F01-002, TC-F01-003 in `tests/testthat/test-Qualtrics_WorkbookHeaders.R`.

The synthetic examples retain existing documented public-site/valid-shortcode selection and normalized return fields. They do not independently approve broader sensor-selection policy or historical-workbook compatibility. Fixed range capacity and other findings remain separate.

## REQ-F02-001: preserve accumulated unresolved records

Authority/confidence: **Verified requirement authority**, from the user's explicit 2026-12-10 instruction to preserve the accumulated list, corroborated by the documented append contract. An empty category must leave the accumulated unresolved table unchanged, including its rows, fields and schema. A nonempty category continues to append its newly flagged records without dropping carried-forward or earlier-category records.

Implementation: `concentrate_unresolved_monitor_qualtrics()` and nested `add_unresolved_rows()` in `R/Qualtrics_Helper_Secondary.R:425-449`. Downstream importance: the monthly report writes the result to `UnresolvedMonitor.csv`. This decision does not establish duplicate handling, resolution-status filtering or monthly-report transaction policy.

TC-F02-001 through TC-F02-005 map to this requirement in `tests/testthat/test-Qualtrics_UnresolvedMonitor.R`. MQ-I10 verifies the downstream CSV write with synthetic inputs in a scratch root. [Unit evidence](F02/RESOLUTION.md) · [MQ-I10 evidence](TEST_SUITE/RESULTS.md#mq-i10-current-report-carries-issues-forward)

## REQ-F03-001: confirmation for incomplete monthly downloads

The user's 2026-12-14 request supersedes the [2026-12-10 PurpleAir failure decision](F03/RESOLUTION.md). After all requests finish, an incomplete PurpleAir or Clarity download reports the month and failed sensor or organization IDs with their frequencies. In `MANUAL` mode, interactive R asks once before writing the archives. `Y` saves the available data and appends the usual `COMPLETED` entry, which causes subsequent runs to skip the month. `N` preserves existing archive files and log rows, allowing a retry.

Non-interactive `MANUAL` runs follow the `N` behavior. An affirmative answer records completion even when every request fails. Successful downloads require no confirmation. PurpleAir empty histories and invalid Clarity reports count as failed requests. [Download guide](../vignettes/download-monthly-data.Rmd#incomplete-downloads)

TC-F03-001 through TC-F03-005 cover failure reporting, declining, retry, and success for `save_purpleAir_to_csv()`. TC-F03-006 replays accepted PurpleAir results and TC-F03-007 covers confirmation and archive output for `save_clarity_to_csv()`. [Test design](TEST_DESIGN.md#req-f03-001-failure-console-log-and-retry-oracles)

## REQ-F03-002 Monthly download automation modes

The user's automation request adds `automatic_download` to both monthly download functions. The argument defaults to `AUTOMATIC_DOWNLOAD`, with `MANUAL` as the fallback when the variable is unset. The exact accepted values are `AUTO_ACCEPT`, `AUTO_REJECT`, and `MANUAL`. Validation occurs before requests and archive or log writes.

`AUTO_ACCEPT` applies the existing `Y` behavior without prompting. `AUTO_REJECT` applies the existing `N` behavior without prompting. `MANUAL` follows the confirmation rule above. All valid modes save and log complete downloads. An explicit mode overrides the environment for the current call. [Human reference](../human_doc/Monthly_Download_Automation.md) · [Test design](TEST_DESIGN.md#req-f03-002-monthly-download-automation-modes)

## REQ-F04-001: explicit records-folder propagation and environment default

Authority/confidence: **Verified requirement authority**, from the user's 2026-12-10 instruction to add downstream records_folder arguments and default to RECORDS_ROOT_FOLDER when omitted. The selected records workbook folder must propagate through monitor/reference readers, reference shortcode/co-location lookups, Clarity reference splitting, downloads, monthly analysis loaders/rendering, and instant-report metadata reads. Explicit B takes precedence over environment A; omission uses Sys.getenv("RECORDS_ROOT_FOLDER"). New arguments are appended so existing positional parameters keep their meaning. Existing reports retain their public records_root_folder name and forward it as records_folder.

Derived implementation invariant (inferred, not an additional user policy): argument routing is local and should not mutate process environment state. Removing reports' former temporary Sys.setenv/on.exit mechanism makes that property observable during metadata reads. Exact sensor/reference/co-location expectations follow the existing documented interfaces and hand-specified input associations; no new scientific classification policy is introduced.

TC-F04-001 through TC-F04-008 map to this requirement in `tests/testthat/test-Records_Folder.R`. Real synthetic A/B workbooks deliberately differ in monitor IDs, reference IDs and shortcodes. Explicit NULL/empty-folder fallback is not newly specified; the user selected omitted-argument defaults. F-04B archive/upload/Qualtrics snapshot paths use UPLOAD_ROOT_FOLDER and remain outside this decision. Late report metadata calls are statically inspected; full PDF/report execution remains unverified.

## REQ-F16-001: download tests must not read unused private configuration

Authority/confidence: **Verified requirement authority** from the user's 2026-12-10 approval to remove the private-file reads if unused. Both downloader test files assigned env_path/envs without consuming them. Their unused `.RExtEnvTest` reads must be removed while preserving existing dummy credentials, offline fixtures and assertions.

TC-F16-001 and TC-F16-002 identify execution of the existing Clarity and PurpleAir fixture tests without that ignored file. They are execution-evidence IDs, not new tests. The full suite previously stopped at both reads; after their removal it passes with existing warnings. [F16/RESOLUTION.md](F16/RESOLUTION.md) records this bounded setup verification. Scientific validity and the separate F-17 dependency concerns are outside this decision.

## REQ-F05-001: retain Celsius in Clarity screening and reports

Authority/confidence: **Verified requirement authority** from the user's 2026-12-10 choice, "Ah... okey. Keep everything in Celsius for consistency", following the offered Clarity Celsius/60-degree alternative. For this F-05 decision, Clarity API/archive/report temperature values remain Celsius. The default spike threshold is 60 degrees C, equivalent to the previously discussed 140 degrees F; comparison remains strictly greater than the threshold. Explicit temperature_threshold arguments use degrees C. Graph labels must state Celsius and plotting must preserve supplied temperature values.

Temperature plot limits are derived from the supplied data, rather than assigning an arbitrary numeric Celsius limit. This is an implementation choice supporting the approved display-unit correction and avoiding censorship of negative or high values. Other series' plot limits remain outside this change. The decision concerns the Clarity path discussed in F-05; PurpleAir's provider-specific unit contract is not changed.

TC-F05-001 through TC-F05-004 exercise the default Celsius boundary, explicit Celsius threshold, existing other-variable thresholds and the actual temperature template plot. Four cases / ten assertions pass, all four targeted mutations are detected and the full suite passes with existing warnings. Original discussion remains in [F05/DISCUSSION.md](F05/DISCUSSION.md); execution and limits are in [F05/RESOLUTION.md](F05/RESOLUTION.md). Verification status: resolved within the approved Clarity Celsius scope; full report/PDF generation remains untested.

## REQ-F06-001 Clarity hourly raw internal humidity screening

On 2026-12-11 the user approved treating `relHumidInternal1HourMean.raw` as humidity in the Clarity helper. The helper's documented humidity default and the project draft specify 101% relative humidity. A reading qualifies as a spike only when it exceeds the applicable cutoff. An explicit `humidity_threshold` supplies that cutoff for the Clarity field under the existing helper contract. [Decision and source evidence](F06/DISCUSSION.md).

The default and override were verified through TC-F06-001 and TC-F06-002. TC-F06-003 checks the existing thresholds for conventional humidity names and unclassified fields. [F06/RESOLUTION.md](F06/RESOLUTION.md).

## REQ-F07-001 Clarity historical report diagnostics

The user approved continued use of the first URL on 2026-12-11, with a console note pointing to Clarity's polling guide if the one-file behavior changes. A report containing additional URLs must warn and still download the first file. Both historical retrieval entry points use this policy.

A failed report, exhausted polling, or unavailable file must raise an actionable error at retrieval. Include the report ID when available and the provider's reason when supplied. A failed monthly run must remain eligible for retry. [Discussion and provider evidence](F07/DISCUSSION.md).

TC-F07-001 through TC-F07-007 verified this policy with synthetic report responses, controlled file fetches, and the monthly completion log. [F07/RESOLUTION.md](F07/RESOLUTION.md).

## REQ-F08-001 Qualtrics host selection for sends

On 2026-12-11 the user authorized using `base_url` in the distribution helper and forwarding the selected host through the weekly survey, monthly survey and reminder send workflows. Mailing-list creation, contact addition and distribution must use the same selected HTTPS base URL. The default is `https://usf.az1.qualtrics.com`. Append new optional parameters to preserve existing positional calls. [Discussion and Qualtrics reference](F08/DISCUSSION.md).

TC-F08-001 through TC-F08-005 verified default and selected hosts at the actual HTTP request boundary. The reminder case also verified selection of the current week's response file. [F08/RESOLUTION.md](F08/RESOLUTION.md).

## REQ-F09-001 Preserve existing setup configuration

The user requested confirmation before replacing a different existing value. Save new keys and confirmed changes. Keep declined or unselected settings, existing values for generated defaults, comments and unrelated lines. Confirm by key name so credential values stay out of the replacement prompts. Provision folders only for the accepted paths from the current run.

## REQ-F09-002 Collect SMTP sender settings

When SMTP is selected, prompt for the SMTP2GO API key and sender address, saving them as `SMTP_API` and `SMTP_SENDER` under the same confirmation rules. Explain key creation and sender verification before collecting them. [Discussion](F09/DISCUSSION.md), [API keys](https://support.smtp2go.com/hc/en-gb/articles/20733554340249-API-Keys) and [verified senders](https://support.smtp2go.com/hc/en-gb/articles/9150216032537-Verified-Senders-Sender-Domain-vs-Single-Sender-Emails).

TC-F09-001 through TC-F09-006 verified the setup policies using synthetic settings and prompts. [F09/RESOLUTION.md](F09/RESOLUTION.md).

## REQ-F10-001 Highlight the 75% completeness boundary

The user approved following the SOP in both instant-report templates. A missing-only summary is yellow when at least 75% complete and red below 75%. The corresponding cutoff is 25% missing, inclusive for yellow. A complete, issue-free summary is green. The missing-only rule applies to both recent checks and archived completeness. [SOP evidence and discussion](F10/DISCUSSION.md).

TC-F10-001 through TC-F10-004 verified the colors for both providers, including a mixed-issue summary. [F10/RESOLUTION.md](F10/RESOLUTION.md).

## REQ-F11-001 Document the approved anomaly rules

The user approved documenting the inclusive 95% trend threshold, the existing flat-run duration of more than 12 elapsed hours, and the PM2.5 spike cutoff above 100 µg/m³. SOP revision 4 records these rules in both provider sections and includes a change record. [F11/RESOLUTION.md](F11/RESOLUTION.md).

## REQ-F12-001 Correct analytical report averaging-period labels

The user approved keeping the 35 µg/m³ PM2.5 line on daily, site-comparison, hour-of-day and day-of-week plots. Label it as an EPA 24-hour reference and note that the 24-hour limit is shown for reference only. The NO2 raw and calibrated descriptive table calls use one-hour data and must supply hourly labels. [F12/DISCUSSION.md](F12/DISCUSSION.md) and [EPA NAAQS table](https://www.epa.gov/criteria-air-pollutants/naaqs-table).

TC-F12-001 through TC-F12-005 verified the plot and template behavior. A rendered sample verified placement of the reference text in an hourly plot. [F12/RESOLUTION.md](F12/RESOLUTION.md).

## REQ-F13-001 Disclose readings above the descriptive-table cutoff

The user approved retaining the inclusive table maximum of 500 and requested a warning below any affected graph with the value and time of every reading above 500. This applies to the PM2.5 and NO2 analytical reports. Use the supplied observation timestamps, which preserve their time even on plots grouped by date, hour of day, or day of week. Include device and series where applicable to distinguish measurements. The other analytical reporting policies in F-13 remain open. [Discussion](F13/DISCUSSION.md).

## REQ-F13-002 Limit the plot display to 60 and preserve the plotted statistics

The user approved keeping the upper plot limit at 60 and including positive readings above it in the boxplot medians. The analytical plots calculate their statistics from the available measurements before applying the display range. Flag readings strictly above 60 underneath the corresponding figures with their value and original timestamp. Readings above 500 appear in the existing 500 warning list. [Discussion](F13/DISCUSSION.md#plot-limits).

## REQ-F13-003 Choose a report timezone and convert before grouping

The user approved fixed UTC-05:00 as the default for the analysis and both instant report entry points. An explicit `timezone` selects an IANA timezone. The report converts timestamps to that clock before assigning days, weekdays, or hours. Instant report queries use the local previous month through the exclusive start of the next month, expressed in UTC for the providers. The displayed axes, last-seen times, archived samples and plot warning entries use the selected timezone. The archived input files use the original UTC download calendar. [Clarity report request](https://api-docs.clarity.io/v2/measurements/report-request.html) and [PurpleAir history requests](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623).

## Download time and calendar requirements

- **REQ-UT-002.** Parse and process download timestamps in UTC. Apply the requested timezone at output while preserving the instant, including both occurrences of a repeated local hour. Interpret timestamps without an explicit input offset in UTC. [User-approved testing rule](../TESTING_PROTOCOL.md#temporal-correctness) · [Formatter contract](../man/format_timestamp.Rd) · [Converter contract](../man/convert_to_time.Rd)
- **REQ-UT-005.** Use the first and last dates of the previous UTC calendar month in archive filenames. Clarity reference names use two-digit years. Clarity and PurpleAir sensor names use four-digit years. [Clarity sensor contract](../man/save_clarity_aq_to_csv.Rd) · [Clarity reference contract](../man/save_clarity_aq_reference_to_csv.Rd) · [PurpleAir sensor contract](../man/save_aq_to_csv.Rd)
- **REQ-IT-003.** Clarity and PurpleAir monthly requests include the start of the preceding UTC month and exclude the start of the current UTC month for each requested frequency. Archive names use the last date of the preceding month. [Clarity endpoint contract](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters) · [PurpleAir history contract](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623) · [Integration case plan](../test-plan/INTEGRATION_TEST_PLAN.md#it-004-month-boundaries-at-the-provider-request)

## REQ-UT-007 PurpleAir status response integrity

Accept a numeric or character vector of sensor IDs and return the requested status fields with their sensor IDs. Preserve valid zeros and map missing measurements to `NA`. The API query represents the IDs as a single comma-separated `show_only` value. [Status helper contract](../man/get_multi_sensors_status.Rd) · [Query reference](https://mazamascience.github.io/AirSensor2/reference/PurpleAir_getSensorsData.html)

## REQ-UT-018 Validate Clarity download rows and reference exports

Reject `NULL`, zero-row data, and any row with a missing or blank `datasourceId`. The historical download error identifies the report. The direct reference export raises a clear error before creating a file. [Writer contract](../man/save_clarity_aq_reference_to_csv.Rd) · [Issue-03 decision](../test-plan/TESTING_ISSUES.md#issue-03-clarity-reference-splitting-fails-on-no-match)

## REQ-IT-005 Clarity completion and measurement preservation

An empty report or a missing datasource ID fails that report request and invokes the monthly confirmation rule. A nonempty Clarity report with identified rows can complete when a tracked sensor has no readings or measurement values are missing or unusual. Archive available readings as supplied, including missing PM2.5 and negative NO₂. Write the existing error CSV for a tracked sensor with zero rows when its organization report succeeds. QA/QC evaluates the available data and flags sensor omissions and measurement abnormalities. [Integration plan](../test-plan/INTEGRATION_TEST_PLAN.md#6-air-quality-risks-and-open-policies)

## REQ-F13-004 Report reference measurements only in the calibrated series

The user confirmed that reference monitors provide calibrated comparison measurements. The PM2.5 and NO2 reports must exclude reference readings from raw descriptive tables, raw plot series, and their cutoff warning lists. Reference measurements must display when the raw input column is absent or unexpectedly populated. Explain the distinction in the note at the top of Descriptive Statistics. [Discussion](F13/DISCUSSION.md#reference-monitors-in-raw-boxplots).

## REQ-F14-001 Count each expected archive hour once per field

The user approved correcting archived completeness and recording the duplicate scenario as an edge case. For each sensor and field, count each expected UTC hour in the archive month when at least one row at that timestamp has a nonmissing value. Exclude repeated observations, invalid or off-grid timestamps, and times outside the archive month from the coverage count. Keep the existing result categories and compare coverage with the UTC archive month. [Discussion](F14/DISCUSSION.md#archived-completeness-counts-rows).

## REQ-F15-001 Validate PurpleAir sensor indexes at four through six digits

The user approved applying the provider's published range to every existing PurpleAir sensor ID check. Accept indexes made up of four through six decimal digits in monitor tracking and archive filenames. Use the full ID to associate archived files and report labels. Record the range in the PurpleAir instructions in a new SOP revision. [PurpleAir sensor index guide](https://community.purpleair.com/t/sensor-indexes-and-read-keys/4000) and [discussion](F15/DISCUSSION.md#sensor-id-lengths).

## REQ-F15-002 Cite the PurpleAir calibrated estimate in the report

Place a note at the start of the calibrated daily PM2.5 statistics section identifying the PurpleAir `pm2.5_alt` estimate as ALT-CF3 and linking to the method's documentation. [PurpleAir API documentation](https://community.purpleair.com/t/what-is-the-difference-between-cf-1-atm-and-alt/6442) and [Wallace et al. (2021)](https://doi.org/10.1016/j.atmosenv.2021.118432).

## REQ-F17-001 Resolve package functions independently of session startup order

The user approved fixing the Qualtrics month calculation and checking for similar dependency lookups across the package. Package functions and report code must resolve these dependencies in a fresh R session. The existing month offsets, CSV formats and report results still apply. [Discussion](F17/DISCUSSION.md) and [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Package-Dependencies).

## REQ-F17-002 Require R 4.4.2 or later

Declare R 4.4.2 as the package minimum in `DESCRIPTION`. Verify declared package and R version constraints on that release. Record the decision in a separate text note in `human_doc` for future manuscript updates. [Decision note](<../human_doc/CoAirSensor minimum R version.txt>).

## REQ-F18-001 Bundle report templates and support setup overrides

Install all six default templates with the package. Let users select a custom template folder during setup and apply matching files for omitted template arguments. Existing explicit template paths take priority. Stage bundled templates for rendering in a writable directory. [Discussion](F18/DISCUSSION.md).

## REQ-F19-001 Send recipients as a flat JSON array

Both SMTP2GO email helpers must send `to` as a flat array of address strings for one or more recipients. Record the provider's request contract in a code comment beside the normalization. [User decision](F19/DISCUSSION.md) and [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).

## REQ-F19-002 Detect SMTP2GO processing failures in HTTP 200 responses

When SMTP2GO supplies a positive failed count or failure details, raise an error with the available submission counts and details. The weekly and monthly Qualtrics report workflows must stop before writing a successful send entry for such a response. Preserve the parsed response of a successful submission and document the error condition. [User decision](F19/DISCUSSION.md#api-processing-failures) and [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).

## REQ-F20-001 Log accepted report email submissions only

Record `SendReport` for a weekly or monthly report only after the email provider confirms acceptance. Keep PDF-only reports eligible for a later send. Raise an error for failed or unconfirmed sends before writing the action. [User decision](F20/DISCUSSION.md#pdf-only-runs-record-sendreport).

## REQ-F20-002 Date selection and historical prerequisites

Default to the current reference date and accept an explicit date at report and download entry points. Reject future calendar dates before starting external requests or writing output. The reference date selects the current calendar week or month for Qualtrics and analysis reports and the preceding month for sensor downloads and instant reports. Use saved inputs for the selected period. Honor a completed download or a confirmed report send for that period before attempting more work. Historical monthly Qualtrics PDFs may read the active unresolved-monitor list without editing it. [User decision](F20/DISCUSSION.md#monthly-qualtrics-reports-use-the-current-month).

## REQ-F20-003 Include occupied workbook rows after row 100

Read from the existing row-2 headers through the last populated row within each tracking reader's supported columns. Infer column types across that range so eligible rows survive long stretches of blanks. An asterisk in the answer text remains the intended abnormal marker. Appendix B continues to use random archive samples. [User decision](DECISION_LOG.md#approved-f-20-f-04b-and-f-14-decisions).

## REQ-F04-002 Propagate one upload root per Qualtrics workflow

Use the selected upload root for each workflow's local logs, roster and question files, and snapshots as applicable. Default to `UPLOAD_ROOT_FOLDER`. The weekly template updater accepts the previous `log_root_folder` argument as the default for its upload root. [User decision](DECISION_LOG.md#approved-f-20-f-04b-and-f-14-decisions).

## REQ-F14-002 Split prolonged runs across unobserved hours

On an hourly series, a gap exceeding one elapsed hour starts a new run even when the readings on either side match. The default flat-run threshold is strictly more than 12 elapsed hours. Calendar-month completeness includes every expected hour in the archive window. [User decision](DECISION_LOG.md#approved-f-20-f-04b-and-f-14-decisions).

## REQ-CLARITY-TRACKING-001 Warn and skip unlisted Clarity datasources

The user approved warning when a returned sensor is absent from the tracking workbook and excluding its data from the archive. The selected workbook supplies recognized monitor and reference IDs. The monthly download can archive valid tracked sensor readings when zero tracked references match. [Decision and verification](CLARITY_TRACKING/RESULTS.md)

## Monthly analysis report output

**REQ-AR-001.** The user's 2026-12-14 request places both analysis reports in `Analysis-Report/YYYY-MM/` in the upload root and calls for a setup prompt. `YYYY-MM` is the selected data month in the report timezone. Setup offers to create the base folder in an accepted `UPLOAD_ROOT_FOLDER`. Rendering creates the destination as needed. The bundled filenames are retained and custom templates supply the output format. [Report help](../man/render_monthly_analysis_reports.Rd) · [Setup help](../man/setup_helper.Rd)

**REQ-AR-002.** Both PDFs render without the reported ggplot2 unknown-label diagnostic. The paired boxplots identify the raw and calibrated series, and the reports retain their charts and measurement cutoff notes. [Verification](VERIFICATION_REPORT.md#monthly-analysis-report-output)
