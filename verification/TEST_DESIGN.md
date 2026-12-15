# Test design status

Initial step-1 status: no tests were designed or implemented during repository investigation. The user subsequently approved F-01 canonical headers, F-02 accumulation preservation, F-03 incomplete-download behavior and F-04A records-folder propagation; scoped regression designs follow.

Existing tests and their limitations are inventoried in [TESTS_CONFIGURATION_DATA.md](TESTS_CONFIGURATION_DATA.md). Candidate rules, contradictions, and missing authority are recorded in [REQUIREMENTS.md](REQUIREMENTS.md) and [FINDINGS.md](FINDINGS.md). Only approved requirements receive test/traceability entries here; F-04B archive/upload roots and other findings remain unresolved.

## Monthly analysis report output

The White-box workflow cases use literal destination paths under scratch upload roots. A timestamp of `2026-07-01 04:30 UTC` belongs to July in New York and to June at fixed UTC−05:00. Two explicit templates sharing a basename must produce two distinct filenames for April. An ordinary file at the May destination must survive and stop both renders. Scripted setup covers both answers, a declined root replacement, and a direct rerun with an existing April report. [Requirements](REQUIREMENTS.md#monthly-analysis-report-output) · [Traceability](TRACEABILITY.csv)

The plot cases knit both paired-boxplot chunks and check the result for its figure and cutoff notes without the diagnostic. Helper checks verify the paired fill legend has both series and the hourly and weekday plots have no colour label. The installed smoke case checks that a custom HTML report embeds a plot under a Windows path with spaces and a dotted directory. A separate render from synthetic CSVs and an XLSX workbook checks that both real PDFs contain charts and cutoff notes. [Verification](VERIFICATION_REPORT.md#monthly-analysis-report-output)

## Monthly Qualtrics Survey design

The [monthly procedures](../test-plan/MONTHLY_QUALTRICS_SURVEY.md) record the fixture inputs, independent oracles and plausible defects for eight White-box helper groups, fourteen White-box integration cases, and four Black-box acceptance cases. The acceptance cases derive review month, eligible sensors, issue dispositions and tracker updates from SOP F1c revision 5 and the user's answers. The other cases use source review to design mocks or fixtures and derive their expected results independently. Each integration case requires its own mock and file-access review. [Requirements](REQUIREMENTS.md#monthly-qualtrics-survey-workflow-contracts) · [Traceability](TRACEABILITY.csv)

MQ-F01-U01 and MQ-F01-U02 are White-box unit regressions for REQ-MQ-004. Both use temporary CSV files and the user-approved maximum of one analyst. The roster case gives Alex the `Analyst` role and a separate user the `Admin` role. It expects Alex alone, then an error naming `MainPersonnel.csv` when Casey is added as a second `Analyst`. The saved response case accepts Alex's `Online` answer, then expects an error naming the export when Casey's `Offline` answer is added under a different `RecipientEmail`. This catches a guard that accepts two analysts, counts other roster roles or cannot identify the invalid input. [User decision](DECISION_LOG.md#enforce-the-monthly-one-analyst-rule) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f01-monthly-one-analyst-validation)

MQ-F02-U01 is a White-box unit regression for REQ-MQ-002. The creation function receives synthetic activation and publication failures, a response for an unpublished version, and a response identifying a different survey. In each case May has no completion entry and the existing April entry is preserved. The first import returns `SV_MQMayNew2026`, which is reused until that survey is confirmed published. The case checks the exact import, activation, publication and log call order, preservation and cleanup of the pending file, and suppression of a repeat after completion. [User decision](DECISION_LOG.md#monthly-creation-completion-after-publication) · [Version response](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/create-survey-version-response/) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f02-confirmation-before-monthly-creation-logging)

MQ-F03-U01 through MQ-F03-U04 are White-box unit regressions for REQ-MQ-010. The request helper case captures GET, POST and PUT for question `QID1` and checks their documented paths at USF and at the explicit CA1 host. The shared matrix and unresolved-question cases require the selected host at both package API calls. The monthly entry-point case stubs its update and logging helpers and checks that `QID1`, `QID66` and `QID67` all receive the default host or the explicit host. These cases expose an alternate default or a dropped override. [User decision](DECISION_LOG.md#qualtrics-default-datacenter-and-weekly-test-evidence) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f03-qualtrics-question-routing)

MQ-F07-U01 is a White-box unit regression for REQ-MQ-009. It selects May 2026 and gives the decoy root a valid May marker. The selected root initially has no update file, then an empty log, then monthly entries in April, June and May 2025 plus a weekly entry in May 2026. Each attempt must raise a contextual error before a mocked Qualtrics call or a completion write. A single May 2 monthly entry and a pair dated May 2 and 17 each permit the same expected creation calls. The date fixtures distinguish the approved calendar-month rule from accepting neighboring months, the wrong action, or exactly one update. [User decision](DECISION_LOG.md#monthly-template-update-required-before-creation) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f07-monthly-template-update-prerequisite)

MQ-F08-U01 is a White-box unit regression for REQ-IT-004. Seed an April response that says `Offline` and its question-description CSV. The client mock first returns zero rows with the expected columns and a question map. The user-approved rule requires an error, both CSV hashes to match the seeded files, and zero retrieval log writes. A one-row retry with `Online` must save both exports and record both retrieval actions. The sequence exposes acceptance of empty data and accidental rejection of a normal single submission. [User decision](DECISION_LOG.md#failed-or-unusable-monthly-response-export) · [Execution evidence](TEST_SUITE/RESULTS.md#mq-f08-empty-monthly-response-export)

MQ-I09 derives its oracle from the approved historical-input and selected-root requirements. The April log names both exports and only the response exists in the selected root. The question descriptions in the decoy root make cross-root borrowing possible. The case requires an error naming the selected root's missing file and checks zero calls, file inventories, hashes and absence of a report directory. These checks distinguish the expected failure from an unrelated error, silent completion or creation of any report output. [MQ-I09 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i09-historical-input-missing-before-rendering) · [Run evidence](TEST_SUITE/RESULTS.md#mq-i09-missing-historical-question-file)

MQ-I10 derives the literal two-row tracker expectation from the approved carry-forward and asterisk rules. The April `TrackingFail` remains open because the analyst answers `No`. The May `Weak Wi-Fi (*)` answer adds one `HealthFail` for the May PurpleAir monitor. Unstarred tracking, archive and Clarity answers leave the set of new issues at one. The renderer captures the previous issue and note to verify that the answer reached the report, and input hashes verify that PDF-only generation preserved the send log and saved files. [MQ-I10 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i10-current-report-carries-issues-forward) · [Run evidence](TEST_SUITE/RESULTS.md#mq-i10-current-report-carries-issues-forward)

MQ-I11 uses the roster roles as the recipient oracle and the SMTP2GO documentation for the serialized request shape. The renderer writes fixed binary bytes. The test decodes the captured attachment through `jsonlite` and compares it with those bytes independently of the production encoder. A hash at the HTTP boundary verifies that `SendReport` is absent at submission. The returned acceptance must add one April entry. Removing the scratch snapshot then checks that repeating the send with a completion marker returns without requiring the workbook, rendering or submitting. [MQ-I11 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i11-confirmed-email-submission-and-duplicate-suppression) · [SMTP2GO contract](EXTERNAL_INTERFACES.md#smtp2go-acceptance-replay-for-mq-i11) · [Run evidence](TEST_SUITE/RESULTS.md#mq-i11-confirmed-email-submission-and-duplicate-suppression)

MQ-I12 applies the processing-failure and positive-acceptance rules to two attempts on the same April files. The first HTTP 200 carries a partial rejection with a positive success count. The second carries zero successes and no failure details. Distinct errors show that each response reached the relevant check. The captured second request verifies that partial rejection left the report eligible. Comparing original file hashes after each attempt detects false send completion or writes to the active tracker during historical reporting. [MQ-I12 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i12-http-200-without-a-successful-email) · [Run evidence](TEST_SUITE/RESULTS.md#mq-i12-http-200-without-a-successful-email)

MQ-I13 uses the required render-before-submit handoff and confirmed-send logging rule. The render stub receives the expected April path and raises a known error before writing a file. A distinct error from any attempted submission would fail the case. Call counts and the scratch file inventory verify that rendering was attempted once and that the error stopped the workflow before email, report output or log changes. File hashes back the preservation assertions. [MQ-I13 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i13-render-failure-stops-email-submission) · [Run evidence](TEST_SUITE/RESULTS.md#mq-i13-render-failure-stops-email-submission)

MQ-I14 uses the user's approved installed-template and historical-report rules. The synthetic April workbook and responses carry `555901` at `APPA` and `CLAPR001` at `APCL`. An independent PDF text extractor checks the literal IDs and site codes and the April subtitle after the real renderer runs. The signature check, installed namespace and template paths, and template inventory and hashes verify that the installed template produced a real PDF without editing the installed files. Scratch input hashes verify historical preservation. [MQ-I14 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-i14-render-the-installed-monthly-template-locally) · [Run evidence](TEST_SUITE/RESULTS.md#mq-i14-render-the-installed-monthly-template-locally)

MQ-B01 uses the SOP's review-calendar rule, public workflow arguments, and the Qualtrics request schema. May 4 corresponds to the May invitation cycle and April measurements. Distinct synthetic IDs in the creation log expose a link to the wrong month's survey. The subject assertion accepts written and numeric May 2026 formats. The log assertion checks preservation of the two original rows and the new May `SendSurvey` date and action after the mocked distribution response. [MQ-B01 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b01-the-monthly-invitation-identifies-the-review-cycle) · [Run evidence](TEST_SUITE/RESULTS.md#mq-b01-the-monthly-invitation-identifies-the-review-cycle)

MQ-B02 derives the expected checklist from the SOP's public-device rule and 4-to-6-digit index range. Both public devices use the same site name and short code to expose a grouping error. Adding the private device leaves the two expected public indexes identical across variants. The provider's `ChoiceOrder` and `Choices` fields identify the displayed rows, and comparison of the sorted index vector detects duplicates regardless of display order. The snapshot and log checks use the public updater contract and the recorded MQ-I01 evidence. [MQ-B02 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b02-the-purpleair-checklist-covers-each-eligible-device) · [Run evidence](TEST_SUITE/RESULTS.md#mq-b02-the-purpleair-checklist-covers-each-eligible-device)

MQ-B03 applies the SOP's requirement to preserve the analyst's disposition and note for each occurrence. Device `1234` is common to all three issues, two issues share a month and two share a reason. The tracker, resolution columns and note columns list the issues in different orders. A literal expected table keyed by month, device and reason exposes missing or swapped values. The May retrieval filename and log checks follow the public contract and recorded MQ-I06 evidence. [MQ-B03 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b03-report-data-associates-a-resolved-repeat-issue-with-its-note) · [Run evidence](TEST_SUITE/RESULTS.md#mq-b03-report-data-associates-a-resolved-repeat-issue-with-its-note)

The saved May submission in MQ-B04 marks March's `HealthFail` for `1234` resolved and keeps April's open. Under the clarified rule, the tracker must contain April as `No` and may retain March as `Yes`. Ordinary monitor answers have no asterisk and add no new issues. The signature check verifies the real May PDF. The June updater reads the tracker as written and both captured follow-up questions must contain April alone. The tracker assertion runs after the June checks so both outcomes are observable in one replay. [MQ-B04 procedure](../test-plan/MONTHLY_QUALTRICS_SURVEY.md#mq-b04-the-next-survey-offers-only-open-issues) · [Assertion check](TEST_SUITE/RESULTS.md#mq-b04-revised-tracker-assertion)

## REQ-F01-001: independent header/association regressions

Authority: the user's canonical-heading decision, the supplied workbook schema, and documented normalized output fields. The fixture explicitly spells those headings; it does not call package setup to construct inputs or expected results. Tests use real temporary XLSX files written by the existing openxlsx dependency and read by production readxl. Only local input files and environment roots are substituted; the reader/selection/normalization logic executes unchanged.

Synthetic MonitorStatus has four deliberately distinct rows: public SITE-A -> DTEST01 / Park A; private SITE-B -> 555001 / Private B; public SITE-C -> 555002 / School C; public short-code X -> DTEST02 / Short D. Documented public/valid-shortcode selection leaves the first and third rows. Exact expected ID/code/site triples are hand-written in the assertions. This checks that header correction preserves association and excludes the other two rows.

Synthetic SitesAndHosts has Alex Avery / alex@example.test / SITE-A; Casey Cole / casey@example.test / SITE-C; and Skip Short / skip@example.test / X. The expected first two names/emails/site codes and simple two-word name parts are hand-written. No real personnel or sensor records are used. Headings start in row 2 to match the documented workbook layout; snapshot filenames are literal `CAMNMonitorTracking_2026-04-01.xlsx` for fixed date 2026-04-15, independently of package filename helpers.

| Test | Behavior / pass condition | Plausible defect detected |
| --- | --- | --- |
| TC-F01-001 | Qualtrics metadata reader returns exact public valid device/site triples from canonical headings | Old `Data sharing setting` lookup, wrong row/association |
| TC-F01-002 | Snapshot monitor reader returns the same hand-written triples | Old `Location short code` or `Data sharing setting` lookup |
| TC-F01-003 | Snapshot personnel reader returns exact names, emails, site codes and name parts | Old `Host contact person` or `Short code` lookup |

All three fail with missing-column errors on original production source and pass after correction. Individual heading reversions in an isolated copy test sensitivity to all five changed references; results are recorded in MUTATION_REPORT.md. No legacy-header rejection contract, scientific threshold, completeness policy, live survey behavior, database behavior or performance expectation is introduced by these tests. Missing/invalid workbooks and row-capacity policy remain outside F-01.

## REQ-F02-001: independent accumulation-preservation regressions

Authority: the user's preservation instruction and the documented append contract. The oracle for no new issues is identity: same accumulated rows/fields/schema. For new issues, expected rows are literal synthetic examples appended to explicitly specified earlier records, using base rbind rather than a production helper to construct the expected table. Only a local alias's upstream Sys.Date is stubbed to 2026-04-15; production consolidation logic executes unmocked.

Synthetic incoming records: OLD1 / Earlier site 1 / TrackingFail / No from 2026-02-01, and OLD2 / Earlier site 2 / HealthFail / Yes from 2026-03-01. Synthetic monitor rows are PA1 / Site A and CN1 / Site B with all six relevant question columns initially No. A selected field gets `Issue (*)` to mark a single category. Expected new rows use literal 2026-04-01 dates, the corresponding ID/site, documented reason code, and No status. All-six expected rows are specified separately. No expected result is obtained from the function under test or a production dependency sharing the accumulation logic.

| Test | Required behavior / independent pass condition | Incorrect behavior detected |
| --- | --- | --- |
| TC-F02-001 | All categories clear: output identical to the two incoming records | Empty category clears carried-forward rows/statuses |
| TC-F02-002 | One PA tracking issue and empty incoming table: exactly one hand-specified record survives | Later empty category erases the new issue |
| TC-F02-003 | Each of the six categories alone: exact incoming two rows plus its one expected new row | Gaps before/after append clear earlier records or lose new rows; wrong ID/site/reason association |
| TC-F02-004 | All six categories: exact incoming two rows plus six expected rows | Replacement instead of append; earlier categories lost |
| TC-F02-005 | No observations: incoming table unchanged, including zero-row schema | NULL output or loss of carried-forward rows/schema |

The tests have five blocks and 11 assertions, covering nonempty/empty accumulation, category gaps and an all-nonempty positive control. Before correction, ten assertions fail; the all-six control passes. Testthat reports its ten-failure reporting limit, preserved in the log. After correction all eleven assertions pass. Both original-empty-return and replace-instead-of-append mutations are detected by relevant behavioral assertions. No duplicate policy, status filtering or scientific threshold rule is introduced. Invalid/malformed question schemas and full report persistence are outside this decision.

## REQ-F03-001: failure, console, log and retry oracles

The White-box PurpleAir unit cases use two synthetic sensors, 555001 and 555002, and the run date 2026-05-02. The log starts with a March completion row. The stubs record four possible requests per attempt and raise errors for named sensor and frequency pairs. An interactive decline or unattended failure preserves the prior log bytes and records zero export calls. A healthy retry appends exactly one April completion row after four more requests. The next call skips that month.

| Test | Input / pass condition | Defect detected |
| --- | --- | --- |
| TC-F03-001 | One daily failure prompts once after four requests. Declining saves nothing. | Daily failure bypasses confirmation |
| TC-F03-002 | One hourly failure is reported without prompting or writing in an unattended run. | Unattended run accepts incomplete data |
| TC-F03-003 | Failures at both frequencies produce both labels and one prompt. | Failure reporting drops one frequency |
| TC-F03-004 | Decline, retry successfully, then skip the completed month. | Premature or duplicate completion |
| TC-F03-005 | Full success appends one completion row without a prompt. | Prompt or guard blocks a successful archive |
| TC-F03-006 | Replay seven available and one empty PurpleAir sensor history per frequency. Answer `Y` after checking zero CSVs and rows, then verify 14 CSVs against the provider fixtures and one completion row. | Archives written before approval, failed histories exported, or approval ignored |
| TC-F03-007 | Return hourly rows for `D_A` and `D_REFERENCE` only, with the other three Clarity requests failing. Confirm all four requests precede the prompt. `N` leaves no CSVs and no log row, `Y` writes the two hourly CSVs and a log row, and `Y` after four failures writes only a log row. | Early exit loses available reports, premature writes, or incorrect completion |

## REQ-F03-002 Monthly download automation modes

These White-box regressions run both monthly download entry points with one synthetic sensor per provider, a run date of May 2, 2026, and a prior March completion row. Provider stubs return one daily row and can fail the hourly request. The tests record the prompt calls and verify the real archive CSVs and logs against the requested mode.

| Test | Expected result | Defect detected |
| --- | --- | --- |
| TC-DL-MODE-001 | Environment `AUTO_REJECT` skips the prompt and writes nothing. Retrying with environment `AUTO_ACCEPT` writes the daily row and one April completion entry without prompting in a non-interactive session. | Ignores the environment setting, prompts during automation, or loses the partial data |
| TC-DL-MODE-002 | With environment `AUTO_ACCEPT`, an explicit `AUTO_REJECT` leaves the prior log and archive alone. Explicit interactive `MANUAL` prompts once before saving. | Environment takes precedence over the argument or manual confirmation is bypassed |
| TC-DL-MODE-003 | When both requests succeed, `AUTO_REJECT` writes both CSVs and completes the month. | Reject mode suppresses valid data |
| TC-DL-MODE-004 | Both entry points reject invalid environment and argument values without provider calls, new CSVs, or a completion row. | Invalid configuration falls through to a valid mode or starts a download |

## REQ-F04-001: A/B records-folder routing oracles

Hand-specified real XLSX fixtures have canonical headers at row 2 and all three sheets. A has Clarity D_A, PurpleAir 555001, reference R_A/REF-A; B has D_B, 555002, reference R_B/REF-B. Monitor shortcodes match only their own workbook's reference code, so B selection with Co-located subtype detects both the main workbook path and nested reference path. Expected IDs/codes are literal or enumerated independently of production setup. Output folder scaffolding uses existing setup only for arrangement; it does not generate the expected metadata.

The environment points to A while explicit calls select B. Default calls must select A. The old second positional sensor-filter argument is exercised. Download/report metadata wrappers execute the real reader and then stop at an exact sentinel before service calls. Report tests capture the environment inside that read, since an after-only check would miss temporary mutation. Analysis loaders read tiny real synthetic archive CSVs; renderer tests stub loader/render boundaries and verify both folder arguments. Clarity's download-to-reference-splitter link has its own routing test with a synthetic API response and a sentinel before exports.

| Test | Independent pass condition | Detectable defect |
| --- | --- | --- |
| TC-F04-001 | All three monitor branches choose B; co-location matches B; omitted folder chooses A; positional filter retained | Main/nested path ignores override or positional compatibility breaks |
| TC-F04-002 | Reference reader and shortcode helper choose B explicitly and A by default | Reference folder or nested shortcode forwarding lost |
| TC-F04-003 | Reference splitter keeps R_B explicitly, R_A by default | Splitter uses environment instead of selected workbook |
| TC-F04-004 | Both download entry points select B after real validation | Validated folder not forwarded to metadata |
| TC-F04-005 | Both real monthly loaders return B metadata/reference identities | Analysis drops records argument or mixes references |
| TC-F04-006 | Analysis renderer forwards B to both loaders, A when omitted | Renderer loses override/default |
| TC-F04-007 | Both reports select B while environment remains A during/after metadata read | Report ignores argument or mutates global environment |
| TC-F04-008 | Clarity download forwards B into reference splitting | Later reference selection loses the records argument |

The original copy reports ten missing-argument/routing/state failures (default reporting cap retained). Corrected code passes eight cases / 44 assertions. Three old Helper_File mock signatures were mechanically adapted to accept forwarded arguments; expected outputs/assertions were unchanged. Both recorded download workflows also pass under explicit synthetic F-16/F-17 accommodations. F-17 is separately disclosed: these real analysis/date checks explicitly attach lubridate. No live requests, PDF rendering or production data is used. Late report reads are verified by inspection only; upload/archive/Qualtrics root behavior is F-04B, not tested or changed here.

## F-16 setup regression verification

REQ-F16-001 follows the user's approval to remove unused private-file reads. Oracle: both existing offline downloader test files must load and execute their unchanged assertions without the ignored `.RExtEnvTest`. TC-F16-001/002 identify those existing workflow executions. No new test, fixture or dependency is needed for this deletion.

The same full-suite command in a tracked-only copy fails at both unused reads before the change and passes after it. The private file remains absent. No synthetic DCF or extra lubridate attachment is supplied by the runner; existing test/package setup still applies. [F16/RESOLUTION.md](F16/RESOLUTION.md) links both logs. This establishes removal of the setup dependency; it does not independently validate scientific expectations in every existing test or resolve F-17.

## F-05 Celsius regression design

REQ-F05-001 comes from the user's choice of Celsius after the explicit 60 degrees C alternative. Independent oracle: 140 degrees F equals exactly 60 degrees C; the existing documented strict comparison excludes exactly 60 and includes 60.1/70. No production helper calculates expected values.

| Case | Independent pass condition | Detectable defect |
| --- | --- | --- |
| TC-F05-001 | Raw/value temperature metric names return only 60.1 and 70 as spikes from -5, 25, 59.9, 60, 60.1, 70, NA | Fahrenheit numeric cutoff or non-strict boundary; value conversion |
| TC-F05-002 | Explicit Celsius cutoff is respected and spike values retain their input units | Ignored override or implicit conversion |
| TC-F05-003 | PM/NO2 defaults still flag only values strictly above 100 | Unrelated variable threshold changed |
| TC-F05-004 | Real template temperature plot labels degrees C and preserves negative/high Celsius values | Fahrenheit label, Fahrenheit conversion, or fixed-limit clipping |

Template verification extracts only required actual function definitions and the temperature-plot assignment from the R Markdown source. It builds ggplot data without rendering a PDF or evaluating service/table chunks. The source copy includes tracked data-raw templates. The template-only test explicitly skips if that repository asset is absent in an installed-package layout; helper cases still execute. No new library attachment masks separate F-17 concerns. Expected plot values and spike rows are hand-specified. Planned isolated mutations restore 140, change > to >=, restore the Fahrenheit label and reintroduce fixed temperature limits.

Execution: the original source produces exactly four behavioral failures (two default-temperature cases, label and clipped values). Corrected source passes all four cases / ten assertions without skips. All four planned isolated mutations are detected by their expected cases, and the restored full suite passes. [F05/RESOLUTION.md](F05/RESOLUTION.md) records exact scope, commands and raw evidence. Pollutant controls preserve existing interfaces; they do not independently approve those scientific thresholds. No full PDF or live service is exercised.

## F-06 Clarity humidity regression design

REQ-F06-001 applies the documented 101% default and strict comparison to the report's exact humidity field, as approved by the user. The expected spikes below are specified directly from the cutoff and synthetic readings.

| Case | Oracle | Defect detected |
| --- | --- | --- |
| TC-F06-001 | From 99, 100, 100.5, 101, 101.1, 102 and NA, the 101% default flags 101.1 and 102 | Fallback to 100, inclusive cutoff, missing value flagged |
| TC-F06-002 | With a 102% override, only 102.1 qualifies among 100.5, 101.5, 102 and 102.1 | Override bypassed or comparison made inclusive |
| TC-F06-003 | From 100, 100.5, 101 and 101.1, existing `Humidity` naming flags 101.1, and an unclassified column flags 100.5, 101 and 101.1 | Regression in existing recognition or generic fallback |

The default and override cases failed on the original source with the expected additional spikes. All three cases and four assertions passed with the correction. [F06/RESOLUTION.md](F06/RESOLUTION.md).

## F-07 Clarity historical report diagnostics

REQ-F07-001 takes the URL policy and console requirements from the user's decision. Mock the network and pause boundaries and use a distinct timestamp in each file to verify which content is returned. Use a temporary completion log to verify retry eligibility.

| Case | Expected behavior |
| --- | --- |
| TC-F07-001 | One URL prints the provider guide note and returns the first file without warning |
| TC-F07-002 | Two URLs produce the note and one warning, and both retrieval entry points read only the first file |
| TC-F07-003 | Provider-declared failure raises an error with report ID and provider reason in both entry points |
| TC-F07-004 | Fifty pending responses exhaust the polling budget and raise an explicit timeout |
| TC-F07-005 | A successful job without a download URL, or a file fetch that fails, produces a report-specific error |
| TC-F07-006 | Invalid status, failed poll request and missing report ID are identified at retrieval |
| TC-F07-007 | An unattended monthly run reports the provider failure and preserves the completion log so the next invocation can try again |

The targeted suite passed seven cases and 26 assertions with the correction. It uses local mocks at the HTTP and sleep boundaries, with the retrieval helpers, poller and monthly workflow executed as production code. [F07/RESOLUTION.md](F07/RESOLUTION.md).

## F-08 Qualtrics host routing

REQ-F08-001 comes from the user's chosen host policy. The tests capture the actual requests at the HTTP boundary. Expected addresses use literal default and alternate hosts, endpoint paths, and synthetic IDs. The send workflows execute their real mailing-list, contact and distribution code with mock contact data and logs.

| Case | Expected behavior |
| --- | --- |
| TC-F08-001 | The distribution helper POSTs to the USF default or the explicitly supplied host |
| TC-F08-002 | The mailing-list helper uses the default or supplied host for both list creation and contact addition |
| TC-F08-003 | The weekly sender routes all three requests to the default or selected host |
| TC-F08-004 | The monthly sender routes all three requests to the default or selected host |
| TC-F08-005 | The reminder sender selects the current week's response file and routes all three requests to the default or selected host |

The original code failed each case. The corrected code passed all five cases and 11 assertions. A later week's response row in the mock log distinguishes correct reminder filtering from use of the latest filename across all weeks. [F08/RESOLUTION.md](F08/RESOLUTION.md).

## F-09 Setup configuration and sender

Use the interactive setup entry point in development mode with scripted answers and a synthetic file. Mock folder and workbook creation and check which paths reach them. Compare the stored lines directly with the original and the explicitly accepted edits.

| Case | Expected behavior |
| --- | --- |
| TC-F09-001 | A mix of accepted and declined replacements preserves other settings and provisions only an accepted path |
| TC-F09-002 | Identical settings keep their formatting and do not prompt for replacement |
| TC-F09-003 | Generated defaults fill absent keys and preserve custom values |
| TC-F09-004 | A fresh SMTP setup prompts for the sender and explains API key creation and sender verification |
| TC-F09-005 | A failed replace leaves the original file intact and stops folder provisioning |
| TC-F09-006 | A change to the file during confirmation is preserved and setup asks the user to retry |

The corrected code passed all six cases and 27 assertions. The edit-during-confirmation case covers both approval and rejection of a proposed replacement. [F09/RESOLUTION.md](F09/RESOLUTION.md).

## F-10 Completeness table colors

The approved boundary comes from the SOP and the equality `540 / 720 = 0.75`. Expect yellow for a missing-only summary with 179 or 180 hours missing and red for 181. Verify the actual background colors assigned by the template's `colorColumn()` function for recent and archived labels.

| Case | Expected behavior |
| --- | --- |
| TC-F10-001 | Clarity tables show green at 100%, yellow just above and at 75%, and red below |
| TC-F10-002 | PurpleAir tables show the same cutoff |
| TC-F10-003 | Clarity mixed issues and malformed summaries are red |
| TC-F10-004 | PurpleAir mixed issues and malformed summaries are red |

The original templates failed all four cases. The corrected templates passed all four cases and matched the independently derived colors in the synthetic 720-hour example. [F10/RESOLUTION.md](F10/RESOLUTION.md).

## F-12 Analytical report averaging-period labels

Build each PM2.5 plot from a small synthetic series. Independently check for the line at 35, the annotation identifying its 24-hour averaging period, and the caption that explains its reference use. Read the NO2 table calls from the source template to check the hourly input fields and matching labels.

| Case | Expected behavior |
| --- | --- |
| TC-F12-001 | Daily device plot shows the correctly labeled 35 reference and caption |
| TC-F12-002 | Daily site comparison shows the same reference and caption |
| TC-F12-003 | Hour-of-day plot keeps the 35 reference and explicitly labels the 24-hour period |
| TC-F12-004 | Day-of-week plot keeps the same reference and caption |
| TC-F12-005 | NO2 raw and calibrated descriptive calls supply hourly labels for their one-hour inputs |

All five cases passed with the correction. The hour-of-day case also verifies that the PM2.5-specific caption is unset on an NO2 plot. [F12/RESOLUTION.md](F12/RESOLUTION.md).

## F-13 Descriptive-table cutoff warning

Use known values of 10, 500, 500.01, and 610 with distinct timestamps. The first two count in the table and the latter two must appear beneath the corresponding plot. Check the original timestamps, raw and calibrated labels, and device association. Verify both report templates and exercise the plot layouts that can group readings or graph pairs.

| Case | Expected behavior |
| --- | --- |
| TC-F13-001 | A reading of 500 contributes to the count and summary statistics |
| TC-F13-002 | Daily device and site plots report each reading with its original timestamp and identity |
| TC-F13-003 | Hourly plot groups list readings strictly above 500 and omit the warning when none qualify |
| TC-F13-004 | Both template chunks place the paired boxplot warning list below the figure |
| TC-F13-005 | Both plots in a two-column row are represented when a NULL placeholder is skipped |
| TC-F13-006 | When every reading exceeds 500, the summary can be printed with count zero and blank statistics |

## F-13 Analytical plot range

Use 10, 20, 60, and 90 in a single boxplot group. The median is `(20 + 60) / 2 = 40` and the mean is `180 / 4 = 45`, with a display window of 0–60. The plotted group still includes 90 in its statistics. The warning list includes 90 and its supplied timestamp. A value of 60 alone must leave the 60 warning absent. Exercise the actual report chunks for both pollutants, and check the previous threshold at exactly 500 alongside values strictly above it.

| Case | Expected behavior |
| --- | --- |
| TC-F13-003 | Exactly 500 is listed in the plot warning and omitted from the higher-threshold warning |
| TC-F13-004 | Both templates print the two warning thresholds and their readings below the exported figure |
| TC-F13-007 | Hour-of-day boxes and mean lines include above-range readings, with a display maximum of 60 and a strict warning boundary |
| TC-F13-008 | Day-of-week boxes and mean lines preserve the observations above the display maximum |
| TC-F13-009 | Both paired boxes use their full input and each above-range reading appears once in the notes |

## F-13 Configurable report timezone

On July 13 at 04:30 UTC, fixed UTC-05 yields Sunday at 23:30 and Eastern daylight time yields Monday at 00:30. In January both offsets are UTC-05. For a March report in local Eastern time, the provider window is March 1 at 05:00 UTC through April 1 at 04:00 UTC, an exclusive end and 743 hourly samples. A separate fall-back case distinguishes the two occurrences of 01:00 by offset. Tests use known input instants and synthetic provider payloads.

| Case | Expected behavior |
| --- | --- |
| TC-F13-010 | Default and selected hour and weekday groups use the converted clock, including the out-of-range timestamp |
| TC-F13-011 | Daily device and site-comparison plots use the selected calendar date |
| TC-F13-012 | QA distinguishes repeated wall times and counts hourly samples in months with offset changes |
| TC-F13-013 | Analysis forwards the selected timezone to both templates and selects the archive month by the report clock |
| TC-F13-014 | Both instant templates plot the original instants in the chosen timezone and label the datetime axis accordingly |
| TC-F13-015 | UTC strings, explicit offsets, epochs and missing values preserve the intended timestamps |
| TC-F13-016 | Both instant entry points use the local month at the provider boundary and knit actual report templates with the selected timezone |

## F-13 Calibrated-only reference monitors

Use ordinary sensor readings of 10–20, a reference monitor with spurious raw values of 880 and 881, and a second reference monitor that has no raw column. Give the second reference monitor a calibrated value over 60. Check plotted series, legends, and cutoff notes, as well as raw and calibrated descriptive tables in both source templates. An empty raw input list represents a report with calibrated reference data only.

| Case | Expected behavior |
| --- | --- |
| TC-F13-017 | Paired plots retain both series for ordinary sensors and only the calibrated series and warnings for reference monitors |
| TC-F13-018 | A daily reference plot accepts a calibrated field by itself and identifies the series in the legend |
| TC-F13-019 | Both templates place the note above the statistics and exclude references from raw tables, paired plots, and daily device trends |
| TC-F13-020 | A reference-only analysis can print its raw table with zero rows |

## F-14 Archived completeness edge cases

Use four expected hours ending April 30 at 23:00 UTC. With three covered hours, independent arithmetic gives 25% missing regardless of extra rows. A position with one missing value and one zero measurement is covered for that field. Repository April 2026 recordings show zero repeated hours for ordinary sensors, so the duplicate scenario is a synthetic regression case. The workflow check uses a duplicated March timestamp and an April timestamp. Only one of 744 UTC March hours is covered, producing 99.87% missing. [Recorded provider audit](F14/recorded-hours-audit.txt).

| Case | Expected behavior |
| --- | --- |
| TC-F14-001 | Duplicate rows, including equivalent timestamps with different offsets, cover one hour |
| TC-F14-002 | Hours outside the archive window and invalid or off-grid timestamps are excluded |
| TC-F14-003 | Each field covers an hour if any row there has a nonmissing measurement |
| TC-F14-004 | Absent fields return `Null`, and present fields in an empty table report 100% missing |
| TC-F14-005 | Both instant report entry points give the correct archived percentage for the UTC month and render their templates |

## F-15 PurpleAir ID range

Use four, five, and six digit IDs with neighboring invalid lengths and malformed text. Include numeric spreadsheet cells for values such as 100000, which R can otherwise stringify with scientific notation. Generate files with known IDs, including a seven-digit candidate with a later four- or five-digit token. The instant report case supplies only the `12345` archive and expects the separately tracked `1234` to have no archive label.

| Case | Expected behavior |
| --- | --- |
| TC-F15-001 | Both numeric and text workbook columns retain the full four-, five- and six-digit indexes |
| TC-F15-002 | Both readers keep valid daily and hourly archive keys and reject invalid ID tokens, including files with a later numeric token |
| TC-F15-003 | An instant report finds the archived daily and hourly files only for the matching sensor |

TC-F15-004 uses the existing synthetic analysis report check. In Pandoc output for the PM2.5 template, the first paragraph under the calibrated daily statistics heading must identify ALT-CF3 and the `pm2.5_alt` field. The paragraph must link to PurpleAir's field documentation and the Wallace et al. paper. [Execution](F15/alt-report-knit.log).

## F-17 Dependency lookup

| Case | Expected behavior |
| --- | --- |
| TC-F17-001 | A direct Qualtrics helper call reaches exactly one intercepted POST in a fresh session |
| TC-F17-002 | All three archive writers produce the expected filenames for April 1–30 from a May 1 input |
| TC-F17-003 | With `stats` and `utils` unattached, CSV creation and survey choice naming succeed and readings of 10, 20 and 30 yield quartiles of 15, 20 and 25 |
| TC-F17-004 | Both instant templates apply the expected colors to the synthetic completeness values, and report knitting includes the expected monthly and analytical content |
| TC-F17-005 | The dependency audit finds no unresolved function lookup or missing dependency declaration or export in package functions and report and vignette R chunks |
| TC-F17-006 | R 4.4.2 satisfies the package's declared floor and all declared R and package version constraints in the installed runtime and test dependency graph |

## F-18 Bundled report templates

| Case | Expected behavior |
| --- | --- |
| TC-F18-001 | All six defaults resolve outside the checkout. A selected folder with one matching template overrides that file and uses bundled files for the other reports. |
| TC-F18-002 | Setup saves a path with spaces and an apostrophe, preserves the saved path when a change is declined, and clears it when the user selects bundled defaults. |
| TC-F18-003 | The renderer stages bundled inputs and writes output outside the library. Custom inputs retain their own location. |
| TC-F18-004 | Explicit paths bypass default lookup and reach both analysis renders. |
| TC-F18-005 | A scratch installation supplies all six templates. The analysis smoke test renders in a separate working directory and routes a custom override correctly. |

## F-19 SMTP2GO recipient arrays

TC-F19-001 exercises both exported email helpers and inspects the JSON produced by the real httr2 serializer before network I/O. The expected `to` values are flat arrays for one address, two addresses and a named address vector. The named-vector case checks that R names do not become keys in the JSON. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).

TC-F19-002 injects HTTP 200 responses for full acceptance, a partial rejection, a positive count with no failure details, and failure details with no count. The helper must preserve the accepted response and raise an error with available counts and details for the other cases. TC-F19-003 runs both Qualtrics report entry points against scratch logs. Complete and partial rejections must leave the logs at `RetrieveResponse`. Full acceptance must append `SendReport`. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).

## F-20 Report send logs

| Case | Expected behavior |
| --- | --- |
| TC-F20-001 | Both report defaults produce PDFs without attempting email or appending `SendReport`. With email enabled, a confirmed submission appends the action. |
| TC-F20-002 | Both report workflows raise errors for a rejected submission, a zero success count and a response with no success count. Neither log gains a send entry. |
| TC-F20-003 | Real data collectors pass the send guard after PDF-only generation and stop once a later email has been accepted and logged. |

## F-20 Date selection

| Case | Expected behavior |
| --- | --- |
| TC-F20-004 | April 16, 2026 selects the April 1 monthly period and the Sunday April 12 weekly period. The renderer receives the April workbook and the latest recorded responses from the explicit root. Both send logs use their selected period. Removing the workbook after acceptance cannot trigger another send. The active unresolved CSV remains byte-for-byte identical as text. |
| TC-F20-005 | A current period with no responses returns quietly. An earlier period without response entries, a missing recorded description CSV, a missing snapshot, or a future date stops before rendering or emailing. |
| TC-F20-006 | A March reference date selects the February completion entry. An April reference selects a March failure entry and proceeds to API configuration checks. The default selects the month ending immediately before today in UTC. Future dates are rejected before configuration. |
| TC-F20-007 | The entry points reject invalid or future dates and refuse to render historical reports without saved data. Instant reports use the preceding month for both explicit and default reference dates and stop before calling live providers when their archive is unavailable. |
| TC-F20-008 | An omitted monthly analysis date selects the present month in the reporting timezone for both loaders. |

## Workbook, upload-root and prolonged-run decisions

| Case | Independent expectation |
| --- | --- |
| TC-F20-009 | A real workbook with headers on row 2 and valid data on rows 3, 100 and 101 passes schema validation. The device, reference and host IDs in all three rows survive interior blanks and the former row cap. |
| TC-F20-010 | The sole data row on Excel row 1101 retains its text IDs in all four readers. The default 1,000-row type-inference scan otherwise reads its cells as missing. |
| TC-F04-009 | A survey logged in the environment's folder cannot stop creation in the explicit folder. Both sends pick up the survey ID and roster from the explicit folder and log there. |
| TC-F04-010 | Weekly template choices and update logs use the same root for the default, the legacy argument and the explicit upload root. Two scratch roots contain different monitor IDs. |
| TC-F04-011 | The monthly updater copies the records workbook into the explicit root, builds its survey matrix from that copy, loads the explicit root's shortlist and unresolved records, and records the update there. |
| TC-F14-006 | Two identical values, zeros, or recorded missing values 13 hours apart leave 12 unobserved hours and form no long run. Check both providers. |
| TC-F14-007 | Fourteen consecutive hourly readings span 13 elapsed hours. Two such groups separated by an unobserved hour produce two runs. A group spanning exactly 12 hours produces zero flags. A consecutive group of explicitly missing values follows the same threshold. |

## Current suite corrections

The scoped tests use exact ID sets, a fixed UTC clock, literal attachment bytes and provider fixture values keyed by device and frequency. Calendar arithmetic and the Clarity provider contract supply the month-end and request-boundary oracles. The documented reference helper outcome supplies the no-match assertion. [Case mapping and results](TEST_SUITE/RESULTS.md)

## Download cases

| Case | Requirement | Design | Independent expectation and defect detected |
| --- | --- | --- | --- |
| UT-002a | REQ-UT-002 | White-box | New York is five hours behind UTC in January. `12:00Z` displays as `07:00-05:00`. This detects applying the display timezone during parsing. |
| UT-002b | REQ-UT-002 | White-box | On November 2, 2025, `05:30Z` and `06:30Z` are two distinct instants that both display as `01:30` in New York. Their offsets are `-04:00` and `-05:00`. This detects shifting either instant or conflating the repeated hour. |
| UT-006a, UT-008a | REQ-UT-005 | White-box | A March 31, 2024 run archives February 1 through February 29. The literal filename prefixes use four-digit years for sensors and two-digit years for Clarity references. This detects subtracting a month from the run day before identifying the calendar month. |
| IT-004a | REQ-IT-003 | White-box | Inspect the real outgoing Clarity request at the HTTP boundary. Both frequencies start February 1, 2024 at midnight UTC and end just before March 1 at midnight UTC. Clarity excludes the supplied end timestamp. This detects using the last second of February as the endpoint. [Provider contract](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters) |
| UT-007a | REQ-UT-007 | Black-box | The status helper contract specifies requested sensor fields and conversion of missing values to `NA`. A synthetic response provides full IDs `123456` and `12345` in the reverse of request order. Their humidity and temperature pairs are `(48, 70)` and `(null, 0)`. Check exact IDs and compare readings by ID to detect row misassociation, column shifts, or converting missing measurements and zeros to the same value. [Status helper contract](../man/get_multi_sensors_status.Rd) |
| UT-007b | REQ-UT-007 | White-box | Inspect the decoded `show_only` query value at the HTTP boundary. Numeric and character ID vectors and the instant report caller's prejoined string must send the same single value `12345,123456`. This detects a dropped ID or repeated query keys. [Query contract](https://mazamascience.github.io/AirSensor2/reference/PurpleAir_getSensorsData.html) · [Instant report caller](../R/Report_GeneratePurpleAir.R#L128) |
| UT-007c | REQ-UT-007 | White-box | Request hourly history for sensor `123456` with explicit UTC epoch bounds. The synthetic reply provides February 1, 2024, at `00:00Z` and `01:00Z`, with distinct humidity, ALT PM2.5 and ATM PM2.5 values. Match values by field name and retain a numeric zero and one JSON null as `NA`. This detects ID truncation, changed query bounds or averaging, shifted times and scrambled measurements. [History helper contract](../man/get_single_sensor_data_custom.Rd) |
| UT-005a | REQ-UT-006 | White-box | Inspect the request for one specified datasource at the HTTP boundary. The Clarity v2 contract calls for a POST with `report = "datasource-measurements"`, the supplied organization and time window, and a datasource ID array. This detects widening a device request to the organization or changing the requested intervals. [Clarity API contract](https://api-docs.clarity.io/v2/measurements/report-request.html#datasource-parameters) |
| UT-006b | REQ-UT-018 | White-box | Pass `NULL` as the direct reference writer's data input. The user requires an error that explains the missing reference data. The filename requires a datasource ID, so the scratch directory must remain empty. This detects a low-level error during ID extraction or an unusable archive file. |
| UT-006c | REQ-UT-018 | White-box | Pass a zero-row table, a table without the ID column, and tables with missing IDs after a valid first row. Expect the corresponding validation errors and an empty output directory. This detects assuming that the first ID makes every row usable. |
| UT-005b | REQ-UT-018 | White-box | Feed a header-only frame and a report with a blank ID after a valid row through the historical download helper. Expect distinct errors naming the report. This detects returning invalid data for downstream archive filtering. |
| IT-005a | REQ-IT-005 | White-box | Run the Clarity monthly entry point unattended through the real report retrieval and CSV parser. A header-only CSV and a CSV with one valid row followed by a missing ID must produce report-specific failure messages. Both archives stay empty and the existing log row stays byte-for-byte intact. This detects filtering an invalid row out and marking the download complete. |
| IT-004b | REQ-IT-003 | White-box | Run PurpleAir for March 2 and March 31, 2024. The real hourly and daily history queries must include February 1 at midnight UTC and exclude March 1 at midnight UTC. CSV filenames must end the date range on February 29 and the completion log must use February 1. This detects day-of-run dependence or confusing an exclusive request end with an inclusive archive date. [PurpleAir history contract](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623) |
| IT-005b | REQ-IT-005 | White-box | A real scratch workbook tracks `D_A` and `D_B`. The synthetic hourly CSV reports two `D_A` observations with PM2.5 values of blank and `8.25` and NO₂ values of `-2.5` and `0`. Run the real download, archive writer, and archive reader. The observations must reload unchanged, the archive must contain a missing-sensor error CSV for `D_B`, and the completion log must record February once. Repeating the request for February must honor the completion entry. This detects rejecting a partial report or stripping QA inputs during ingestion. |
