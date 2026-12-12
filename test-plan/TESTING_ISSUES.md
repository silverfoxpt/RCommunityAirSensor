# Testing issues found during planning

Review basis `3eb42ed`. Initial R 4.4.2 probes used `Rscript --vanilla`, synthetic inputs and R session temporary output. The calendar probes used lubridate 1.9.4. The [test-fix results](../verification/TEST_SUITE/RESULTS.md) record the cases executed afterward. ISSUE-06 through ISSUE-09 now pass their strengthened checks. ISSUE-11 and ISSUE-12 now expose the corresponding production failures in the ordinary suite.

## Production code findings

The expected behavior and affected call paths below provide the basis for later regression work. Capture the failure against the current source, then record the focused result after the correction. Resolve the listed policy questions before asserting a particular outcome.

### ISSUE-01 Timestamp formatting changes the instant

**High impact. Reproduced in the helper.** `format_timestamp("2025-01-15T12:00:00Z", tz = "America/New_York")` returned `2025-01-15T12:00:00-05:00`. The same UTC instant should display as `2025-01-15T07:00:00-05:00`. The helper parses the character timestamp in the target zone with `Z` treated as a literal. Callers that pass a UTC character timestamp with a non-UTC output zone receive a different instant. [Formatter](../R/Helper_Time.R#L171-L182) · [Public help](../man/format_timestamp.Rd)

**Regression.** UT-002 checks the local string and equality of the represented instant under `REQ-UT-002`. [Planned case](UNIT_TEST_PLAN.md#ut-002-timestamp-instants-and-display) · [Related assertion gap](#issue-11-timestamp-test-checks-offset-shape-only)

### ISSUE-02 Month end downloads generate incorrect filenames

**High impact. Reproduced in all three writers.** `current_date = 2024-03-31` produced `NA-20240229…` filenames for Clarity and PurpleAir sensors and `NA-240229…` for a Clarity reference station. The writers subtract a month before finding the month start. The subtraction evaluates to `NA` because February has no 31st. The documented filenames should begin `20240201-20240229` and `240201-240229` for the respective conventions. [Clarity writers](../R/Download_HelperClarity.R#L41-L111) · [PurpleAir writer](../R/Download_HelperPurpleAir.R#L239-L242) · [Clarity reference naming contract](../man/save_clarity_aq_reference_to_csv.Rd)

**Regression.** UT-006 and UT-008 check literal file names on March 2 and March 31 under `REQ-UT-005`. IT-004 checks the monthly workflow's filename and request agreement. [Clarity writer case](UNIT_TEST_PLAN.md#ut-006-clarity-splitting-and-export) · [PurpleAir writer case](UNIT_TEST_PLAN.md#ut-008-purpleair-export) · [Workflow case](INTEGRATION_TEST_PLAN.md#it-004-month-boundaries-at-the-provider-request)

### ISSUE-03 Clarity reference splitting fails on no match

**High impact. Reproduced in the helpers.** A Clarity input with one sensor row and no matching tracked reference throws `group length is 0 but data length > 0`. The documented error-frame branch creates a row without `datasourceId`, then tries to group it by that field. The monthly caller reaches this split before writing that frequency's sensor files. A separate probe passed `NULL` to the reference writer and reached `dplyr::slice()` before its empty-data branch. [Splitter](../R/Download_HelperClarity.R#L376-L387) · [Splitter help](../man/split_clarity_reference_data_by_datasource.Rd) · [Monthly caller](../R/Download_Clarity.R#L208-L231) · [Reference writer](../R/Download_HelperClarity.R#L92-L113)

**Regression and decision.** UT-006 covers the documented no-match split under `REQ-UT-004`. The missing reference ID behavior and monthly archive/completion policy need decisions under `REQ-UT-018` and `REQ-IT-005`. [Helper case](UNIT_TEST_PLAN.md#ut-006-clarity-splitting-and-export) · [Integration policy](INTEGRATION_TEST_PLAN.md#6-air-quality-risks-and-open-policies)

**Resolved for the monthly no-match path.** The user approved warning and skipping unlisted datasources. When no tracked reference matches, the workflow can save the tracked sensor data without a reference CSV. The direct writer's behavior for a missing reference identifier remains an open helper contract. [Decision and regression results](../verification/CLARITY_TRACKING/RESULTS.md)

**Direct writer and download decision.** The user approved a clear error for a `NULL` or zero-row download and for any row without a `datasourceId`. The historical CSV retrieval and direct reference writer both apply this rule. The original probe recorded a `slice()` error and files with blank or `NA` IDs. UT-006b and UT-006c check the user-facing errors and the absence of an output file. IT-005a verifies that invalid downloads preserve the previous completion log and write no archive CSV. [Writer contract](../man/save_clarity_aq_reference_to_csv.Rd) · [Original probe](../verification/TEST_SUITE/download-reference-id-probe.log) · [Regression results](../verification/TEST_SUITE/RESULTS.md#clarity-download-validation)

### ISSUE-04 Clarity uses the last second as an exclusive request end

**High impact. Source and fixture discrepancy.** The Clarity v2 historical report contract includes the start and excludes the end. The full April 2026 window therefore ends at `2026-05-01T00:00:00Z`. The four recorded POST fixtures use `2026-04-30T23:59:59.000Z`, matching the downloader's default month-boundary call. The effect of the one-second difference on returned aggregation bins remains untested. [Downloader](../R/Download_Clarity.R#L161-L163) · [Recorded request](../tests/testthat/fixtures/clarity-data-api.clarity.io/v2/report-requests-b5cc7c-POST.json) · [Clarity request contract](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters)

**Regression.** IT-004 checks the request end against the provider contract under `REQ-IT-003`. UT-001 independently covers the calendar helper's last-second and next-month modes. [Workflow case](INTEGRATION_TEST_PLAN.md#it-004-month-boundaries-at-the-provider-request) · [Calendar case](UNIT_TEST_PLAN.md#ut-001-calendar-helpers)

### ISSUE-05 Weekly Qualtrics retrieval changes session configuration

**Medium impact. Source and documentation discrepancy.** The help describes externally configured credentials. The function sets `QUALTRICS_API_KEY` and `QUALTRICS_BASE_URL` before fetching and defines no restoration. Later requests in the same session can inherit those values, including after an error. [Retrieval implementation](../R/Qualtrics_Weekly_RetrieveSurvey.R#L96-L108) · [Retrieval help](../man/qualtrics_retrieve_weekly_response.Rd#L54-L60)

**Decision before regression.** `REQ-IT-009` tracks the intended persistence rule. IT-010 can capture the synthetic session state during and after success or failure to demonstrate the approved outcome. [Workflow case](INTEGRATION_TEST_PLAN.md#it-010-qualtrics-retrieval-to-report-inputs)

### ISSUE-10 Qualtrics link expiry can be missing at month end

**Medium impact. Date expression reproduced.** The distribution payload adds one calendar month to the current instant. With `2024-01-31T12:00:00Z`, the calculation and formatter yield `NA`. Provider handling of a payload built with that value remains untested. [Distribution body](../R/Qualtrics_Helper_Main.R#L293-L307)

**Decision before regression.** `REQ-UT-022` tracks the intended expiry when the next month lacks the current day. UT-015 can assert the chosen date from a pinned clock once specified. [Planned case](UNIT_TEST_PLAN.md#ut-015-qualtrics-api-helpers)

### ISSUE-13 PurpleAir status rejects multiple sensor IDs

**Reproduced before HTTP.** `get_multi_sensors_status()` documents a numeric or character vector of IDs and passes the vector directly as `show_only`. The httr2 query builder rejects vectors with more than one item under its default policy. The existing instant report caller joins the IDs before calling the helper. [Helper contract](../man/get_multi_sensors_status.Rd) · [Query construction](../R/Download_HelperPurpleAir.R#L143) · [Instant report caller](../R/Report_GeneratePurpleAir.R#L128)

**Resolved.** The user approved serializing the IDs as one comma-separated `show_only` value. The Black-box UT-007a regression passed. White-box UT-007b verified the same query value for both documented vector types and for the prejoined string used by the instant report caller. [Status cases](../tests/testthat/test-Download_HelperPurpleAir.R#L15) · [Focused run](../verification/TEST_SUITE/download-status-after.log) · [Query parameter reference](https://mazamascience.github.io/AirSensor2/reference/PurpleAir_getSensorsData.html)

## Current test suite findings

These findings concern the assertions, fixtures, and setup of the checked-in tests. The linked cases identify the test changes that would expose a regression or remove a dependency on the caller's session.

### ISSUE-06 Metadata assertions allow empty or duplicate results

**Medium impact. Assertion gap reproduced.** The monitor-type assertions apply `all()` to the result. For a zero-row tibble, those assertions return `TRUE`. The shortcode helper test checks that both results belong to `A` or `B` and that length is two. `c("A", "A")` satisfies both assertions. UT-003 specifies exact selected IDs, cardinality and classifications, and one occurrence of each expected shortcode. [Metadata and shortcode tests](../tests/testthat/test-Helper_File.R#L41-L85) · [UT-003](UNIT_TEST_PLAN.md#ut-003-workbook-and-directory-helpers)

### ISSUE-07 The missing API key test inherits local configuration

**Medium impact. Reproduced with dummy credentials.** `TC-F20-006` expects the April 18 download call to fail for a missing API key and inherits each key from the environment. With dummy keys set in the probe, both entry points reached folder validation and reported the missing folder. The baseline runner clears those settings, so the test can produce a different result in a configured session. By inspection, the same case also derives a completed period from the live clock. With an April 2026 clock after April 18, that period is March, the same period the fixed failure scenario uses. IT-001 scopes the missing-key input and pins the clock. [Date test](../tests/testthat/test-Workflow_Dates.R#L103-L117) · [Baseline runner](../verification/F01/run_tests.R#L7-L10) · [IT-001](INTEGRATION_TEST_PLAN.md#it-001-offline-test-configuration)

### ISSUE-08 Email attachment test uses the production encoding as its oracle

**Medium impact. Assertion and cleanup gap by inspection.** The test derives its expected Base64 and MIME type with the same `base64encode()` and `guess_type()` calls as the helper. It checks forwarding and can miss a shared encoding or MIME assumption. The file persists until session cleanup. UT-014 specifies a literal three-byte payload, `YWJj`, `text/plain` and a case-scoped temporary file. [Existing test](../tests/testthat/test-Helper_Email.R#L194-L231) · [Attachment helper](../R/Helper_Email.R#L163-L167) · [UT-014](UNIT_TEST_PLAN.md#ut-014-smtp-payload-and-response)

### ISSUE-09 Download replays share setup and check mostly file shape

**Medium impact. Setup and assertion gap by inspection.** Each recorded replay changes the mock path and runs its download at file scope. The cases share the artifacts. Most archive assertions cover file counts, name patterns and required columns. Swapping values between devices or dropping measurements can leave those assertions satisfied. IT-001 through IT-003 scope setup and assert exact IDs, frequencies, and values from the outputs. [Clarity replay](../tests/testthat/test-Download_Clarity.R#L33-L104) · [PurpleAir replay](../tests/testthat/test-Download_PurpleAir.R#L14-L96)

### ISSUE-11 Timestamp test checks offset shape only

**High impact. Assertion gap by inspection.** The existing non-UTC formatter case accepts any digit values for the clock and offset in the expected shape. Both `12:00:00-05:00` and `07:00:00-05:00` satisfy the assertions for the same UTC input. UT-002 adds exact local time and instant checks. [Existing assertion](../tests/testthat/test-Helper_Time.R#L47-L51) · [Related code defect](#issue-01-timestamp-formatting-changes-the-instant) · [UT-002](UNIT_TEST_PLAN.md#ut-002-timestamp-instants-and-display)

### ISSUE-12 Archive checks miss month end and unmatched references

**High impact. Coverage gap by inspection.** Both recorded workflows use May 2 as their reference date. The Clarity POST playback accepts the captured request window and the file checks focus on the expected April artifacts. The records test covers reference matches against two workbooks. These cases leave late-month filenames, the provider's exclusive boundary, and the empty reference match without independent assertions. UT-006, UT-008 and IT-004 supply the missing helper and workflow cases. [Clarity replay](../tests/testthat/test-Download_Clarity.R#L87-L104) · [PurpleAir replay](../tests/testthat/test-Download_PurpleAir.R#L78-L95) · [Reference routing tests](../tests/testthat/test-Records_Folder.R#L102-L107) · [IT-004](INTEGRATION_TEST_PLAN.md#it-004-month-boundaries-at-the-provider-request)
