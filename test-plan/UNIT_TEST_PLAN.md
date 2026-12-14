# CoAirSensor unit test plan

Apply [TESTING_PROTOCOL sections 2–6](../TESTING_PROTOCOL.md#2-establish-expected-behavior-independently) using the [unit test prompt](UNIT_TEST_PROMPT.md). The [unit traceability matrix](UNIT_TRACEABILITY.csv) records requirements, case groups, sources and proposed test files. The [integration plan](INTEGRATION_TEST_PLAN.md) covers the companion handoffs. Planned cases are unexecuted. The [issues report](TESTING_ISSUES.md) records source discrepancies and focused probe results.

## Current suite and ownership

The review at `3eb42ed` found 33 R source files and 27 test files. `test-Helper_Time.R`, `test-Helper_File.R`, and `test-Helper_Email.R` provide source-matched examples. Many newer regressions are in behavior-named files. Reuse their expectations and original IDs when expanding a source-matched file. Keep the cross-component parts of mixed files under the integration plan. [Time tests](../tests/testthat/test-Helper_Time.R) · [File tests](../tests/testthat/test-Helper_File.R) · [Email tests](../tests/testthat/test-Helper_Email.R)

| Source in `R/` | Planned unit file in `tests/testthat/` | Cases | Existing coverage to reuse |
| --- | --- | --- | --- |
| `Helper_Time.R` | `test-Helper_Time.R` | UT-001, UT-002 | Calendar and format tests, plus report timezone regressions. [Time](../tests/testthat/test-Helper_Time.R) · [Report timezone](../tests/testthat/test-Report_Timezone.R) |
| `Helper_File.R` | `test-Helper_File.R` | UT-003, UT-004 | Workbook readers, folder creation, archives, ID range. [File](../tests/testthat/test-Helper_File.R) · [Records](../tests/testthat/test-Records_Folder.R) · [ID range](../tests/testthat/test-PurpleAir_IDRange.R) |
| `Download_HelperClarity.R` | `test-Download_HelperClarity.R` | UT-005, UT-006 | Polling, errors and reference routing. [Historical reports](../tests/testthat/test-Clarity_HistoricalReport.R) · [Records](../tests/testthat/test-Records_Folder.R) |
| `Download_HelperPurpleAir.R` | `test-Download_HelperPurpleAir.R` | UT-007, UT-008 | Parser and writer exercised through historical replay. [PurpleAir replay](../tests/testthat/test-Download_PurpleAir.R) |
| `Report_HelperCompleteness.R` | `test-Report_HelperCompleteness.R` | UT-009, UT-010 | Shared logic reached via both provider wrappers. [Archive completeness](../tests/testthat/test-Archive_Completeness.R) · [Prolonged runs](../tests/testthat/test-Report_ProlongedSequences.R) |
| `Report_HelperClarity.R` | `test-Report_HelperClarity.R` | UT-011 | Celsius and humidity regressions, missing hours and prolonged runs. [Temperature](../tests/testthat/test-Clarity_Temperature.R) · [Humidity](../tests/testthat/test-Clarity_Humidity.R) |
| `Report_HelperPurpleAir.R` | `test-Report_HelperPurpleAir.R` | UT-012 | DST, completeness and prolonged runs. [Report timezone](../tests/testthat/test-Report_Timezone.R) · [Prolonged runs](../tests/testthat/test-Report_ProlongedSequences.R) |
| `Analysis_HelperFunction.R` | `test-Analysis_HelperFunction.R` | UT-013 | Cutoffs, boxplots, report periods and reference handling. [Table cutoff](../tests/testthat/test-Analysis_TableCutoff.R) · [Reference series](../tests/testthat/test-Analysis_ReferenceSeries.R) · [Averaging](../tests/testthat/test-Analysis_AveragingLabels.R) |
| `Helper_Email.R` | `test-Helper_Email.R` | UT-014 | Injected transport, wire recipient shape and HTTP 200 processing errors. [Email](../tests/testthat/test-Helper_Email.R) |
| `Qualtrics_Helper_Main.R` | `test-Qualtrics_Helper_Main.R` | UT-015 | Host routing, distribution and contact path. [Distribution host](../tests/testthat/test-Qualtrics_DistributionHost.R) |
| `Qualtrics_Helper_LogicAndFlow.R` | `test-Qualtrics_Helper_LogicAndFlow.R` | UT-016 | Question choices and logic reached through template updates. [Workflow files](../tests/testthat/test-Qualtrics_WorkflowFiles.R) |
| `Qualtrics_Helper_Secondary.R` | `test-Qualtrics_Helper_Secondary.R` | UT-017 | Exact accumulated issue rows, workbook headers and snapshot routing. [Unresolved monitors](../tests/testthat/test-Qualtrics_UnresolvedMonitor.R) · [Workbook headers](../tests/testthat/test-Qualtrics_WorkbookHeaders.R) · [Workflow dates](../tests/testthat/test-Workflow_Dates.R) |
| `Qualtrics_Monthly_UpdateTemplateSurvey.R` | `test-Qualtrics_Monthly_UpdateTemplateSurvey.R` | UT-018 | Snapshot copying and unresolved questions exercised through template updates. [Workflow files](../tests/testthat/test-Qualtrics_WorkflowFiles.R) |
| `userSetupHelper.R` | `test-userSetupHelper.R` | UT-019 | Synthetic prompts, replacement, defaults and concurrent-edit cases. [Setup environment](../tests/testthat/test-Setup_Environment.R) |
| `setupFolderStructure.R` | `test-setupFolderStructure.R` | UT-020 | Folder and workbook validation reached through the workflow fixtures. [Records setup](../tests/testthat/test-Records_Folder.R) |
| `Report_HelperTemplate.R` | `test-Report_HelperTemplate.R` | UT-021 | Default path, overrides and rendering boundaries. [Template paths](../tests/testthat/test-Report_TemplatePaths.R) |

The remaining active source files own workflows. Cover them through their entry points in the [integration plan](INTEGRATION_TEST_PLAN.md), including download orchestrators, instant report generators, monthly analysis loaders and renderer, and the weekly/monthly Qualtrics entry points. The monthly updater and setup are hybrid files with specific helpers above and separate integration cases. `utils-pipe.R` delegates to `magrittr` and the deprecated monthly reminder defines no active function. Their applicable package-loading behavior is exercised through the workflows.

## 2. Establish expected behavior independently

- Use approved project decisions and SOP clauses for scientific thresholds, units, time zones, and preservation rules. For example, Clarity temperature flags are strictly above 60 °C, raw internal humidity flags are strictly above 101%, and distinct covered UTC hours determine archive completeness. [Project requirements](../verification/REQUIREMENTS.md) · [SOP revision 5](<../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v5 Full Automation.docx>)
- Use the documented public input/output contract and independent calculation for source helpers. Calendar arithmetic supplies month boundaries. Literal workbook schemas, CSV rows or JSON objects supply field names, values and types. Fixtures also provide parser examples, with their version recorded where the response shape matters. [Provider interface evidence](../verification/EXTERNAL_INTERFACES.md)
- Classify authority as **Verified**, **Inferred**, **Ambiguous**, **Conflicting**, or **Unspecified** in traceability. Treat a conflict such as the formatter changing a `Z` timestamp's instant as a discrepancy to test against the documented interface. Track unresolved policy before committing to an expected result. [Testing issues](TESTING_ISSUES.md)

## 3. Establish traceability

Use `UT-…` for planned case groups and the existing `REQ-F…` identifiers wherever their approved scope applies. Use `REQ-UT-…` for additional helper contracts or candidate requirements. The matrix ties each case to evidence, source symbols, importance, status and a single planned unit file. Some cases cover parameterized variants of one contract. Historical `TC-F…` results apply to the original regressions. The current plan retains separate rows for behavior awaiting a decision. [Unit traceability](UNIT_TRACEABILITY.csv) · [Historical traceability](../verification/TRACEABILITY.csv)

## 4. Design independent tests

Keep each target helper real. Supply literal inputs and expected results. Use a scratch workbook or CSV when the helper's contract is a local file operation. Inject a response at the narrowest service seam and scope all test state to the case. Check the complete expected result set or a meaningful subset with an exact count. For errors, verify the condition and the observable state at the failing boundary.

### UT-001 Calendar helpers

For `previous_month_bounds()` and `get_last_month_hours()`, assert an ordinary February has 672 UTC hours and leap February 2024 has 696. For reference date `2024-03-31`, expect the last day `2024-02-29` and, with `nextMonth = TRUE`, the end `2024-03-01T00:00:00Z`. Test the timestamp, date-string and POSIXct forms and a January rollover. For March 2026, verify the independently computed durations of 743 hours in New York and 744 hours in UTC. Pin a clock for `checked_workflow_date()` and test a future day and an invalid date. This detects using a fixed month length, the wrong year, or a machine-local clock. [Month bounds](../man/previous_month_bounds.Rd) · [Hour counts](../man/get_last_month_hours.Rd)

### UT-002 Timestamp instants and display

For `format_timestamp()`, `format_report_time()`, `report_time()` and `convert_to_time()`, use named source/target zones and explicit instants where defined by the interface. `2025-01-15T12:00:00Z` is `2025-01-15T07:00:00-05:00` in New York because the winter offset is five hours. Assert both the displayed string and instant. Use distinct `-04:00`/`-05:00` fall-back instants and the Unix epoch zero to check parsing. Cover fixed-offset aliases, invalid zone names, and explicitly formatted timezone-less input in the documented parse zone. Check that `report_template_params()` forwards timezone only to templates that declare it, using two minimal YAML files. This detects a correct-looking string that represents a different instant. [Format help](../man/format_timestamp.Rd) · [Code defect](TESTING_ISSUES.md#issue-01-timestamp-formatting-changes-the-instant) · [Assertion gap](TESTING_ISSUES.md#issue-11-timestamp-test-checks-offset-shape-only)

### UT-003 Workbook and directory helpers

Use a hand-authored row-2 worksheet and a mocked worksheet read where only mapping is under test. Assert the exact returned IDs, owners, normalized names, codes, and site classifications for Clarity, PurpleAir and Qualtrics. Cover row 101 or later through `read_tracking_sheet()` and require `get_reference_site_shortcodes()` to return both `A` and `B` from `A, B, A, NA, ""`. Use distinct fixture values to catch blank rows and a dropped eligible row. Check `create_new_folder()` in a scratch root and its behavior with an existing directory. This detects empty selections that pass membership checks and metadata mapped to the wrong device. [Approved headers and workbook extent](../verification/F20/RESOLUTION.md#workbook-extent-and-report-rules) · [ISSUE-06](TESTING_ISSUES.md#issue-06-metadata-assertions-allow-empty-or-duplicate-results)

### UT-004 Archive readers and sensor identifiers

Use `normalize_purpleair_sensor_ids()` and `purpleair_id_from_filename()` with literal `1000`, `12345`, `123456`, `999999`, and rejected `999`, `1000000`, `1234.5` and `12A4`. Include both supported standard and legacy filenames. Put unrelated digits in the site or owner token. For each provider archive reader, create just the two literal daily/hourly files needed for a known month, plus a distinct decoy. Assert exact keys and readings by frequency and use the documented behavior when required columns are absent. This detects prefix matching, host-dependent date inputs and swapped frequency results. [ID decision](../verification/F15/RESOLUTION.md) · [Clarity reader help](../man/load_clarity_data_from_archive.Rd) · [PurpleAir reader help](../man/load_purple_air_data_from_archive.Rd)

### UT-005 Clarity HTTP helpers

Inspect captured `POST` bodies for distinct device and organization requests, including caller-provided dates and frequencies. Feed local responses to `clarity_poll_report_status()` and the single-device and organization callers to cover pending then success, terminal failure, missing ID or first URL, malformed status, an unavailable CSV, and exhaustion after the documented 50 checks. Stub delays. Check that a valid first URL is used and that additional URLs raise a warning. Check the status and CSV fetch helpers with controlled response bodies. This detects wrong request selection, unconditional success, and the wrong URL or failure context. [F-07 decision and regressions](../verification/F07/RESOLUTION.md)

### UT-006 Clarity splitting and export

Create three literal input rows representing an eligible device, a tracked reference, and an untracked reference. Assert exact membership for both splitters. Exercise the documented no-match reference outcome separately from the monthly completion decision. Verify the device and reference writer filenames and CSV contents for dates `2024-03-02` and `2024-03-31`. The ranges must be `20240201-20240229` and `240201-240229` respectively for the device and reference naming conventions, for either reference date. Assert the documented sensor error-file behavior for missing data and track the reference writer's missing-ID contract. This detects station misrouting, an error row used as a grouping key, and month arithmetic dependent on the reference day. [Split help](../man/split_clarity_reference_data_by_datasource.Rd) · [Device file help](../man/save_clarity_aq_to_csv.Rd) · [Reference file help](../man/save_clarity_aq_reference_to_csv.Rd)

### UT-007 PurpleAir HTTP helpers

Capture the full ID, requested fields, `show_only` list, timestamps and average passed by the history and status helpers. Replay tiny valid JSON `fields`/`data` arrays with two rows containing distinct PM fields, a null and a true zero. Assert literal values, columns and time conversion. Exercise empty histories, mismatch between fields and row lengths, and a failed status or transport. Use the documented error where specified and track unclear malformed-response outcomes as open. This detects values shifted to the wrong measurement column or missingness flattened into zero. [PurpleAir helper contracts](../man/get_single_sensor_data_custom.Rd) · [Status help](../man/get_multi_sensors_status.Rd)

### UT-008 PurpleAir export

Check `save_aq_to_csv()` using a tiny table with a full sensor ID and literal names for hourly and daily output. For dates `2024-03-02` and `2024-03-31`, the same filename prefix `20240201-20240229` is expected. Use separate scratch directories, verify the contents and documented `NULL` error file, and exercise a missing destination. This detects incorrectly dated filenames and misplaced error placeholders. [Writer help](../man/save_aq_to_csv.Rd) · [ISSUE-02](TESTING_ISSUES.md#issue-02-month-end-downloads-generate-incorrect-filenames)

### UT-009 Archive completeness arithmetic

Call `check_archive_field_completeness()` directly with four expected UTC hours. Three distinct covered hours gives `Miss: 25.00 %`. Repeat an existing timestamp, permute rows and add an off-grid or next-period timestamp. None changes coverage. Replace a missing value with zero at the missing hour to get `Full`. Test an absent field versus an empty measured series, malformed timestamps and invalid grid inputs as defined. This detects naive row counts, duplicate inflation and incorrect treatment of zero. [Archive completeness decision](../verification/F14/RESOLUTION.md)

### UT-010 Prolonged runs

Call `find_prolonged_hourly_runs()` directly with typed hourly timestamps. A constant run covering hours `0` through `12` lasts 12 hours and does not qualify. Hours `0` through `13` lasts 13 hours and qualifies. A gap above one hour splits a run even when values match. Test matching observed `NA` values under the documented run behavior and include separate zero and ordinary equal-value cases. This detects substituting a record count for elapsed hours or bridging gaps. [Prolonged-run decision](../verification/F14/RESOLUTION.md#split-prolonged-runs-at-hourly-gaps)

### UT-011 Clarity QA and headers

Test `test_sensor_malfunction_result_report_clarity()`, `test_full_headers_report_clarity()` and the archive coverage adapter with small frames and distinct device IDs. Use `60, 61` °C, `101, 102` percent for raw internal humidity, and `100, 101` for PM2.5. Expect only the higher member of each pair to be flagged. For 20 ascending readings, 19 increase over a preceding reading, or exactly 95%. Repeating the last value yields 18 increases out of 20 and no flag. An interior missing value removes the two affected comparisons while the denominator remains 20. Check missing columns, out-of-order and duplicate instants, and exact missing hours. This detects inclusive spike cutoffs, a wrong trend denominator or reading the wrong sensor. [SOP revision 5](<../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v5 Full Automation.docx>) · [Temperature decision](../verification/F05/RESOLUTION.md) · [Humidity decision](../verification/F06/RESOLUTION.md)

### UT-012 PurpleAir QA and headers

Apply the approved PM2.5, trend and prolonged-run examples to `test_sensor_malfunction_result_report_purpleAir()` with epoch inputs. Use the PurpleAir help for its own temperature and humidity thresholds. Add a small daily or hourly grid for `test_full_timestamp_range_report_purpleAir()` with a known missing instant and duplicate. Check both logical and missing-count outputs. Exercise exact headers and the per-sensor archive adapter. This detects the wrong timestamp representation, a provider-inappropriate unit or a duplicate counted as a new timestamp. [PurpleAir QA help](../man/test_sensor_malfunction_result_report_purpleAir.Rd) · [Range helper](../man/test_full_timestamp_range_report_purpleAir.Rd)

### UT-013 Analysis data and summaries

Cover assembly helpers, plot data, descriptive tables and warning/label helpers with sparse literal input. Use `0, 10, 20, NA, 500, 501` for the table and expect four eligible readings, min `0`, median `15`, max `500`. Keep values above the plot display limit in the appropriate statistics and check warning rows with their original timestamps. Supply one distinct calibrated reference value and check that it is excluded from the raw series. Check hourly/daily labels and grouping using built plot data and known keys. Use authorized tolerances or documented rounding for numerical outputs. This detects counting `NA`, excluding the boundary value, clipping before statistics and joining reference data into raw summaries. [Analysis requirements](../verification/F13/RESOLUTION.md) · [Averaging labels](../verification/F12/RESOLUTION.md)

### UT-014 SMTP payload and response

Use `.send_email_smtp2go_request()`, the two wrappers and `require_smtp2go_acceptance()` with an injected response. Check the flat JSON recipient array for one and multiple addresses, transport error, HTTP 200 with a processing failure, and missing or positive acceptance counts. Use a `.txt` file consisting of the three bytes `abc`. Expect Base64 `YWJj`, its filename, and `text/plain`. Verify the error on a missing attachment before transport and ensure dummy tokens stay out of diagnostics. This detects error responses treated as accepted, shared-library expectations and scalar JSON recipients. [SMTP decisions](../verification/F19/RESOLUTION.md) · [ISSUE-08](TESTING_ISSUES.md#issue-08-email-attachment-test-uses-the-production-encoding-as-its-oracle)

### UT-015 Qualtrics API helpers

Cover request helpers in `Qualtrics_Helper_Main.R` with a table of hand-authored URL paths, HTTP methods, selected hosts and expected request bodies by action. Include survey/QSF, question, flow, contact and distribution operations. For distribution, pin the clock on an ordinary day and check the subject month, delayed send time and individual/multiple setting using literal expected strings. Exercise documented errors and check that a failed request stays a failure at the helper boundary. This detects routing to the default host despite an explicit choice, misplacing the survey ID, or dropping question fields. [Host decision](../verification/F08/RESOLUTION.md) · [Distribution help](../man/distribute_qualtrics_survey.Rd)

### UT-016 Qualtrics logic and question shapes

Test the logic, flow and matrix constructors with literal nested lists. One example has an `EmbeddedField` equality on `RecipientEmail` with `NA` mapped to `"0"`. Two rows with different devices and recipients distinguish ordering and association. Use fixed answer and display logic objects when `changeAnswer = FALSE` to demonstrate exact preservation. For unsupported vector lengths or empty choices, use a documented contract or record the gap. This detects a condition with the wrong address, inverted branch logic or overwritten answers. [Logic help](../man/create_display_logic_qualtrics.Rd) · [Row and logic help](../man/generate_ID_and_email_logics_lists_qualtrics.Rd)

### UT-017 Qualtrics log and response helpers

Use two periods, two roots and literal rows through log readers/writers, `monitor_snapshot_path()`, `get_qualtrics_report_files()` and the response/recipient helpers. Prove that the first `CreateSurvey` ID and the latest response and question-file pointers serve their distinct contracts. Cover a missing prior-period input, a recorded `SendReport` and private or unmatched metadata. For `concentrate_unresolved_monitor_qualtrics()`, retain all pre-existing rows with an empty category and append one documented asterisk-derived issue without losing prior rows. This detects data loss, wrong dated file choices and treating an unrelated send as completion. [Accumulation decision](../verification/F02/RESOLUTION.md) · [Date decision](../verification/F20/RESOLUTION.md#select-report-and-download-dates)

### UT-018 Monthly snapshot and unresolved question helpers

Test `copy_original_QAMonitorFile()` with known scratch bytes, date `2026-04-18`, and literal target `CAMNMonitorTracking_2026-04-01.xlsx`. Check source bytes, existing destination replacement and missing-source failure. For `update_list_unresolved_monitor_qualtrics()`, fake an existing question and use an exact scratch list with one open and one resolved row. Assert only the open row reaches the matrix update and existing answers survive. This detects stale snapshot names and inappropriate question contents. [Snapshot help](../man/copy_original_QAMonitorFile.Rd) · [Unresolved question help](../man/update_list_unresolved_monitor_qualtrics.Rd)

### UT-019 Setup environment helpers

Use scripted responses for `validate_input()` and `ask_yes_no()` and a controlled temporary environment file for `save_setup_environment()`. Cover accepted, declined and unselected settings, comments, defaults, an identical value, and simulated replacement failure or concurrent edit. Use the existing setup regressions to cover the outer configuration flow, including SMTP sender setup. Test values must be synthetic. This detects losing unrelated settings or overwriting a concurrent change. [Setup requirements](../verification/F09/RESOLUTION.md)

### UT-020 Folder and workbook construction helpers

Use exact literal folder names, CSV headers and row-2 Excel headers to check construction and validation independently. Include an existing log with a prior row, wrong header order, an absent sheet/file and a path that is an ordinary file. Use one scratch root for each scenario and read back contents by their contract. Also check the small CSV and sheet creation helpers with an existing-destination case using their documented behavior. This detects a validator and builder agreeing on an incorrect schema or provisioning over existing data. [Folder setup help](../man/setup_folder_and_file_structure.Rd) · [Workbook validation help](../man/check_excel_file.Rd)

### UT-021 Template selection and staging helpers

Test `default_report_template()` with unset, matching, missing-file and nonexistent-folder override conditions. For `render_report_template()`, substitute the renderer to capture its input, parameters and output path. Use scratch outputs and assert the bundled input is staged with identical bytes. Assert the documented handling of a missing template and preserve the distinction between a caller-supplied path and a default. Use IT-012 for real rendering. This detects selecting a stale path or modifying an installed asset. [Template decision](../verification/F18/RESOLUTION.md)

## 5. Coverage and implementation order

Follow the [current sequence](../verification/DECISION_LOG.md#weekly-qualtrics-suite-next).

1. **Time and ingestion.** Retain UT-001 through UT-008 as coverage of the download section. [Download evidence](../verification/SESSION_HANDOFF.md#download-verification)
2. **Monthly Qualtrics Survey.** Finish the monthly helper cases before the first monthly workflow test. UT-014 through UT-018 and UT-021 inform checks of requests, file schemas, state and report staging. [Monthly unit cases](MONTHLY_QUALTRICS_SURVEY.md#unit-plan)
3. **Weekly Qualtrics Survey.** Use the relevant request, state and file helpers from UT-014 through UT-021. Apply setup and template checks where they support the workflow's prerequisites. [Reusable Qualtrics API findings](../verification/EXTERNAL_INTERFACES.md#qualtrics-api-findings-for-weekly-testing) · [Session handoff](../verification/SESSION_HANDOFF.md#start-here)
4. **Instant report and analysis.** Continue with UT-009 through UT-013 for small independent calculations, missing data, timestamp boundaries, row-order invariants, counts, rounding and report statistics.

Use exact expectations for discrete outcomes. Check meaningful classes and column types where consumers depend on them. Use missing-file, write/fetch failure and zero-row variants where documented. Reuse existing cases when their inputs and assertions already detect the same fault. Numeric, scientific, and operational gaps are listed below and in the issues report.

## 6. Air-quality-specific verification

| Risk | Unit focus | Related workflow coverage |
| --- | --- | --- |
| Time | UT-001/002 verify identical instants, leap months, DST and half-open windows. UT-009/010 verify gaps, duplicates, observation order and UTC boundaries. | IT-004, IT-007, IT-008 |
| Measurement | UT-007 and UT-011/012 distinguish provider fields, original units, zero versus `NA`, and the approved spike rules. | IT-002, IT-003, IT-008 |
| Statistics | UT-009 through UT-013 verify denominators, equality at thresholds, elapsed duration, count and median. | IT-007, IT-009 |
| Data integrity | UT-003/004, UT-006/008, UT-013 and UT-017 check full IDs, exact filenames, schema and association. | IT-002/003, IT-009/010 |
| Operations | UT-005/007 and UT-014 through UT-021 check malformed data where specified, request failures, exact logs and preserved files. | IT-005/006, IT-010 through IT-013 |

- **REQ-UT-016** needs a documented rule for ambiguous or invalid timestamps, incompatible provider field/row lengths and other malformed shapes where existing interfaces specify only valid data. The exact output for those inputs remains open. [Provider contracts](../verification/EXTERNAL_INTERFACES.md)
- **REQ-UT-017** needs a controlling statistical and QA policy for quantile conventions, non-finite and negative measurements, and outliers beyond the approved rules. Preserve documented summaries and thresholds and record uncertain decisions. [Scientific policy evidence](../verification/DOCUMENTATION_EVIDENCE.md#unresolved-questions-for-subsequent-steps)
- **REQ-UT-018** requires rejecting empty Clarity downloads and rows without a datasource ID at retrieval and direct reference export. Archived files with mixed IDs or duplicate files for one period still need an archive reader policy. [ISSUE-03](TESTING_ISSUES.md#issue-03-clarity-reference-splitting-fails-on-no-match) · [Integration open policies](INTEGRATION_TEST_PLAN.md#6-air-quality-risks-and-open-policies)
- **REQ-UT-022** needs a Qualtrics expiry rule when the next month lacks the current day. UT-015 covers ordinary dates. The rollover case awaits a defined expiry date. [ISSUE-10](TESTING_ISSUES.md#issue-10-qualtrics-link-expiry-can-be-missing-at-month-end)
