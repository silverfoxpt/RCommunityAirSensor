# Agent test catalog

Jump to [general](#general_instruction_and_info), [download](#download), [monthly Qualtrics](#monthly_qualtrics), [weekly Qualtrics](#weekly_qualtrics), [analysis reports](#analysis_report), [instant reports](#instant_report), or [miscellaneous](#miscellaneous).

Each entry keeps the current tracking ID, test or plan, and available requirement or execution references. Old labels are kept as search values for source tests and Git history. A planned scenario has an independent oracle even when execution is pending. Run evidence and limitations live in the [verification register](../verification/README.md).

The portability verification passed all 227 offline cases, including the monthly and weekly Qualtrics PDFs, and verified the built package in both check profiles. [VER-GEN-311](../verification/README.md#ver-gen-311)

## general_instruction_and_info

### TEST-GEN-901

**Scientific software testing and verification protocol.**

#### Test classification

Record the design approach, test scope and purpose for each new case. The labels can be combined. A case can be a **white-box unit regression**, for example, and also detect a fault during mutation testing.

Prefer a mix of black-box and white-box cases across each workflow. Use black-box cases to check observable behavior against requirements and interface contracts. Use white-box cases to cover important branches, edge cases and failure paths identified in the implementation.

| Category | How to use it |
| --- | --- |
| **Black-box** | Design inputs and assertions from documented requirements and public interfaces before reviewing the relevant implementation. |
| **White-box** | Use knowledge of the implementation to select inputs, setup or assertions. Derive expected behavior independently from documented requirements and contracts. |
| **Unit** | Exercise one function or component in isolation. Control its dependencies when needed to make the result observable and repeatable. |
| **Integration** | Exercise a handoff between components or stages, such as request construction through CSV and log writes. Mock external services when testing offline. |
| **Acceptance** | Verify a user-facing outcome against an approved requirement or SOP, using the workflow's public inputs and outputs. |
| **Regression** | Preserve a check for a previously observed defect or established behavior. For an approved bug fix, capture the failure before the fix when reproducible and confirm the same check passes afterward. Link the case to the relevant finding and verification IDs. |
| **Mutation testing** | Temporarily introduce a plausible fault in an isolated source copy and run existing cases to see whether they catch it. Record the mutation, outcome and detecting test IDs in the verification registry, then restore the source copy. |

For example, [TEST-DNL-372](#test-dnl-372) is a white-box unit regression for PurpleAir status query serialization. [VER-DNL-302](../verification/README.md#ver-dnl-302) records that it caught a mutation that dropped a sensor ID.

1. **Investigate the repository.** Read the package source and help, tests and fixtures, configuration, data and interfaces, SOPs and QAPPs, examples, downstream consumers, build or CI configuration, and relevant history. Trace how inputs, records and outputs cross packages and operations. Record discrepancies between the docs, implementation, tests and actual usage.
2. **Establish the oracle independently.** Prefer approved requirements, scientific or mathematical definitions, SOPs and QAPPs, provider contracts, package help, and producer–consumer contracts. Use implementation as supporting evidence. Classify each requirement as **Verified**, **Inferred**, **Ambiguous**, **Conflicting**, or **Unspecified**. Ask the user to resolve conflicting or missing behavior before designing the affected assertion or running its test. Consult the standalone requirements in `human_doc/` before planning integration cases.
3. **Record traceability.** Use the central [requirements registry](../requirements/README.md) and this catalog to connect requirement, test, code, source, importance, confidence, outcome, and verification evidence. Record an invariant, documented contract or verified regression when a test has no standalone requirement. Identify requirements without tests and cases without independent expectations. Record contracts and expected behavior in the relevant requirement, findings in the [findings register](../known_bugs_and_findings/README.md), and execution and mutation results in the [verification register](../verification/README.md).
4. **Design independent tests.** For each case, state the exact expected behavior, its source, pass conditions, and the incorrect behavior it should catch. Use literal fixtures, hand calculations, independent reference results, or a documented invariant. Use property or metamorphic tests where a precise oracle is unavailable and record the limitation. Cover normal, malformed, missing, invalid and empty inputs, boundaries, types, precision, rounding, order, idempotence, failure, retry and concurrency where the workflow supports it. Prioritize consequences for scientific and operational correctness.
5. **Classify each case.** Apply the [test classification](#test-classification) to the design, scope and purpose of the case.
6. **Implement approved tests.** Use testthat edition 3, keep a unit test file per source file for new cases, and extend established regression files where they already cover the behavior. Group integration tests by workflow or handoff. Exercise real helpers and real package components at the handoff, including CSV and workbook operations. Use scoped synthetic data, clock, timezone, options, random state, roots, credentials and temporary paths. Mock HTTP, client, remote file, database and email boundaries as applicable, fail unexpected requests locally, and use real rendering for the separate rendering checks. Make tests deterministic, readable, repeatable and individually runnable where practical. Record any new dependency and why it is needed.
7. **Review test quality.** Check that exact assertions observe the intended path and fail for plausible defects. Check whether fixture shape, unchanged values, excessive tolerances, superficial format checks, production-derived expectations, execution order or process startup hide a defect. Assert exact IDs and multiplicity where they matter. For serialization use known input such as bytes `abc` with expected Base64 `YWJj`. Pin the clock and explicitly clear missing keys. Match captured readings by real device, field, period and frequency. If the expected output is independent of row order, confirm that by permutation.
8. **Run the authorized scope.** Save the pre-change baseline, run each focused regression and applicable existing tests, then the relevant full suite, package checks, branch and statement coverage where supported, and cross-package or installed tests where feasible. A request to run an existing case or suite authorizes its offline execution within the requested scope. Present new case designs for approval before creating them. Record commands, commit or source copy, package and tool versions, outcomes, prerequisites, warnings, skipped tests, limitations and clean-environment reproducibility. Treat execution, evidence of requirement coverage, and mistakes in the test as separate facts.
9. **Run mutation testing.** In an isolated source copy, introduce temporary changes such as wrong units, shifted time bounds, a missing guard, changed denominator, flipped threshold equality, wrong join keys, dropped deduplication, partial-write behavior or a bypassed quality check. For each change record the affected symbol, mutation, expected and actual detecting case IDs, assertion outcome, survivors or equivalent changes, remaining test gaps, and restoration hashes. Separate unrelated infrastructure or compilation failures from the assertion evidence. Restore the original files after each isolated exercise.
10. **Pause on production defects or unclear behavior.** First validate the expectation independently and identify whether the observation indicates a test error, implementation issue, specification conflict or environment problem. Record evidence, impact, affected callers and file or API effects. Before changing a production behavior, explain the options to the user with a representative input, observed and intended outcomes, and implications for retry, state or reporting. Ask for a decision and resume the affected work once the user responds. Keep tests anchored to the approved expectation.

**Air-quality coverage.** Check UTC archive periods separately from timezones applied to reports. Test exact timestamps and offsets, daylight-saving changes, inclusive starts, exclusive ends, irregular sampling, duplicate/out-of-order observations and aggregation. Verify provider units and field meaning, calibration, QA flags, missing values versus zero, downtime, and treatment of negative or unusual readings under the documented policy. Test denominators, threshold equality, small samples, summary statistics and justified tolerances. Verify ID and metadata association, joins and schemas across raw, archived and reported data. Exercise provider pagination, limits and errors where relevant, partial data, retry, idempotence, partial file writes and interrupted reports.

Start from the current handoff and finish the relevant helper tests before adding workflow integration cases. [INFO-GEN-002](<../other information/README.md#info-gen-002>)

### TEST-GEN-903

**Offline R runner.** Set `$agentRscript` to your Rscript executable and `$agentSourceCopy` to the disposable tracked source tree. Use a UTF-8 locale and a local Pandoc and pdfLaTeX installation for the PDF cases. To select test files, set `$agentTestFilter` to an anchored testthat file filter, such as `'^Helper_Time$'`. Leave the filter unset for a requested full run. To isolate an existing case in a file with other tests, stage the selected `test_that()` block and its fixture helpers in a case-only file in the disposable copy, then select that file and verify the expected case and assertions ran. The file filter applies to test files.

```powershell
$agentRunner = @'
arguments <- commandArgs(trailingOnly = TRUE)
stopifnot(length(arguments) %in% 1:2, dir.exists(arguments[[1]]))

# Tests use their own service credentials, root folders and download mode.
Sys.unsetenv(c(
  "PURPLEAPI", "CLARITYAPI", "AUTOMATIC_DOWNLOAD", "QUALTRICS_API_KEY", "QUALTRICS_BASE_URL",
  "QUALTRICS_LIBRARY_ID", "QUALTRICS_MESSAGE_ID", "QUALTRICS_REMINDER_MESSAGE_ID",
  "QUALTRICS_MAILINGLIST_ID", "QUALTRICS_DIRECTORY_ID",
  "QUALTRICS_WEEKLY_TEMPLATE_ID", "QUALTRICS_MONTHLY_TEMPLATE_ID",
  "WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID", "WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID",
  "WEEKLY_QUALTRICS_TEMPLATE_PA_Q3_ID", "WEEKLY_QUALTRICS_TEMPLATE_CL_Q1_ID",
  "WEEKLY_QUALTRICS_TEMPLATE_CL_Q2_ID", "WEEKLY_QUALTRICS_TEMPLATE_CL_Q3_ID",
  "SMTP_API", "SMTP_SENDER", "UPLOAD_ROOT_FOLDER", "RECORDS_ROOT_FOLDER", "REPORT_TEMPLATE_FOLDER"
))

options(tinytex.install_packages = FALSE)
tlmgr <- unname(Sys.which("tlmgr"))
if (nzchar(tlmgr)) options(tinytex.tlmgr.path = tlmgr)

cat("R runtime:", R.version.string, "\n")
cat("Source copy:", normalizePath(arguments[[1]], winslash = "/"), "\n")
cat("Filter:", if (length(arguments) == 2L) arguments[[2]] else "<all>", "\n")
test_filter <- if (length(arguments) == 2L) arguments[[2]] else NULL
testthat::test_local(
  path = arguments[[1]],
  filter = test_filter,
  reporter = "summary",
  stop_on_failure = TRUE
)
'@
$agentRunArgs = @('--vanilla', '-', $agentSourceCopy)
if ($agentTestFilter) {
  $agentRunArgs += $agentTestFilter
}
$agentRunner | & $agentRscript @agentRunArgs
```

The run clears ambient service and path settings in the R process. Tests supply their own synthetic settings where needed. [VER-GEN-302](../verification/README.md#ver-gen-302)

For installed-package verification, build the source tarball with `R CMD build --no-manual` and run `R CMD check --as-cran --no-manual` on the tarball. The two real PDF cases run in development or with `NOT_CRAN=true` and a working Pandoc and pdfLaTeX installation with the required LaTeX packages. The cases disable automatic LaTeX package installation. The CI workflow provisions those tools, checks current R on Windows, macOS, and Linux, and runs the core suite on Linux with R 4.4.0. [Testthat skip guidance](https://testthat.r-lib.org/articles/skipping.html) · [r-lib Actions check example](https://github.com/r-lib/actions/blob/v2/examples/check-standard.yaml) · [TEST-GEN-913](#test-gen-913)

### TEST-GEN-003

**Workbook and directory helpers.**

Use a hand-authored row-2 worksheet and a mocked worksheet read where only mapping is under test. Assert the exact returned IDs, owners, normalized names, codes, and site classifications for Clarity, PurpleAir and Qualtrics. Cover row 101 or later through `read_tracking_sheet()` and require `get_reference_site_shortcodes()` to return both `A` and `B` from `A, B, A, NA, ""`. Use distinct fixture values to catch blank rows and a dropped eligible row. Check `create_new_folder()` in a scratch root and its behavior with an existing directory. This detects empty selections that pass membership checks and metadata mapped to the wrong device. [REQ-GEN-220](../requirements/README.md#req-gen-220) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [BUG-GEN-106](../known_bugs_and_findings/README.md#bug-gen-106)

Unit plan. Previous label `UT-003`. Requirements [REQ-MQL-001](../requirements/README.md#req-mql-001) · [REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-GEN-220](../requirements/README.md#req-gen-220) · [REQ-GEN-319](../requirements/README.md#req-gen-319). Relevant test code [test-Helper_File.R](../../tests/testthat/test-Helper_File.R).

### TEST-GEN-014

**SMTP payload and response.**

Use `.send_email_smtp2go_request()`, the two wrappers and `require_smtp2go_acceptance()` with an injected response. Check the flat JSON recipient array for one and multiple addresses, transport error, HTTP 200 with a processing failure, and missing or positive acceptance counts. Use a `.txt` file consisting of the three bytes `abc`. Expect Base64 `YWJj`, its filename, and `text/plain`. Verify the error on a missing attachment before transport and ensure dummy tokens stay out of diagnostics. This detects error responses treated as accepted, shared-library expectations and scalar JSON recipients. [BUG-GEN-019](../known_bugs_and_findings/README.md#bug-gen-019) · [BUG-GEN-108](../known_bugs_and_findings/README.md#bug-gen-108)

Unit plan. Previous label `UT-014`. Requirements [REQ-GEN-311](../requirements/README.md#req-gen-311) · [REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-119](../requirements/README.md#req-gen-119) · [REQ-GEN-020](../requirements/README.md#req-gen-020). Relevant test code [test-Helper_Email.R](../../tests/testthat/test-Helper_Email.R).

### TEST-GEN-019

**Setup environment helpers.**

Use scripted responses for `validate_input()` and `ask_yes_no()` and a controlled temporary environment file for `save_setup_environment()`. Cover accepted, declined and unselected settings, comments, defaults, an identical value, and simulated replacement failure or concurrent edit. Use the existing setup regressions to cover the outer configuration flow, including SMTP sender setup. Test values must be synthetic. This detects losing unrelated settings or overwriting a concurrent change. [BUG-GEN-009](../known_bugs_and_findings/README.md#bug-gen-009)

Unit plan. Previous label `UT-019`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009) · [REQ-GEN-109](../requirements/README.md#req-gen-109).

### TEST-GEN-020

**Folder and workbook construction helpers.**

Use exact literal folder names, CSV headers and row-2 Excel headers to check construction and validation independently. Include an existing log with a prior row, wrong header order, an absent sheet/file and a path that is an ordinary file. Use one scratch root for each scenario and read back contents by their contract. Also check the small CSV and sheet creation helpers with an existing-destination case using their documented behavior. This detects a validator and builder agreeing on an incorrect schema or provisioning over existing data. [Folder setup help](../../man/setup_folder_and_file_structure.Rd) · [Workbook validation help](../../man/check_excel_file.Rd)

Unit plan. Previous label `UT-020`. Requirements [REQ-GEN-314](../requirements/README.md#req-gen-314).

### TEST-GEN-021

**Template selection and staging helpers.**

Test `default_report_template()` with unset, matching, missing-file and nonexistent-folder override conditions. For `render_report_template()`, substitute the renderer to capture its input, parameters and output path. Use scratch outputs and assert the bundled input is staged with identical bytes. Assert the documented handling of a missing template and preserve the distinction between a caller-supplied path and a default. Use TEST-GEN-112 for real rendering. This detects selecting a stale path or modifying an installed asset. [BUG-GEN-018](../known_bugs_and_findings/README.md#bug-gen-018)

Unit plan. Previous label `UT-021`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018).

### TEST-GEN-112

**Installed template rendering.**

Build and install into a scratch library and run outside the source checkout with a recorded R, Pandoc and PDF toolchain. Extend the existing installed smoke check with a representative bundled PDF report. Use fixed synthetic inputs and a scratch working/output directory. Assert the expected output path, PDF signature or extractable period label, and unchanged installed template bytes. Check explicit path, configured matching override, and bundled fallback using the existing path tests. This detects a source-directory dependency or output written into installed assets. [BUG-GEN-018](../known_bugs_and_findings/README.md#bug-gen-018)

Integration plan. Previous label `IT-012`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018).

### TEST-GEN-113

**Setup output usable by a workflow.**

In a scratch working directory, exercise `setup_helper(testing = TRUE)` with scripted prompts, a synthetic existing configuration and two candidate roots. Keep the real environment-file writer and directory/workbook provisioning active. Expect declined values and unrelated lines to survive, accepted roots to be the provisioned ones, and the workflow's validators to read the resulting workbook and CSV templates. This detects configuration being saved for one root while data structures are created in another. Reuse existing setup tests for file replacement and concurrent-edit behavior. [BUG-GEN-009](../known_bugs_and_findings/README.md#bug-gen-009) · [Setup tests](../../tests/testthat/test-Setup_Environment.R)

Integration plan. Previous label `IT-013`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009). Relevant test code [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R).

### TEST-GEN-581

All three monitor branches choose B; co-location matches B; omitted folder chooses A; positional filter retained. Detects main/nested path ignores override or positional compatibility breaks.

Previous label `TC-F04-001`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Historical run. Regression passed. Later workflow and suite evidence is in [VER-GEN-004](../verification/README.md#ver-gen-004) and [VER-DNL-016](../verification/README.md#ver-dnl-016).

### TEST-GEN-582

Reference reader and shortcode helper choose B explicitly and A by default. Detects reference folder or nested shortcode forwarding lost.

Previous label `TC-F04-002`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Historical run. Regression passed. Later workflow and suite evidence is in [VER-GEN-004](../verification/README.md#ver-gen-004) and [VER-DNL-016](../verification/README.md#ver-dnl-016).

### TEST-GEN-681

A mix of accepted and declined replacements preserves other settings and provisions only an accepted path

Previous label `TC-F09-001`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009). Related records [VER-GEN-009](../verification/README.md#ver-gen-009). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Regression passed and confirmation mutation detected.

### TEST-GEN-682

**Black-box integration regression.** Re-enter identical paths during setup with an existing environment file and a valid workbook containing a synthetic monitor row. The environment lines and workbook hash stay identical, no replacement prompt appears, and the workbook still validates.

Previous label `TC-F09-002`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009) · [REQ-GEN-321](../requirements/README.md#req-gen-321). The workbook hash assertion failed on the baseline and passed after the fix. [Test source](../../tests/testthat/test-Setup_Environment.R) · [VER-GEN-009](../verification/README.md#ver-gen-009) · [VER-GEN-312](../verification/README.md#ver-gen-312)

### TEST-GEN-683

Generated defaults fill absent keys and preserve custom values

Previous label `TC-F09-003`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009). Related records [VER-GEN-009](../verification/README.md#ver-gen-009). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Regression passed and defaults mutation detected.

### TEST-GEN-684

A fresh SMTP setup prompts for the sender and explains API key creation and sender verification

Previous label `TC-F09-004`. Requirements [REQ-GEN-109](../requirements/README.md#req-gen-109) · [REQ-GEN-009](../requirements/README.md#req-gen-009). Related records [VER-GEN-009](../verification/README.md#ver-gen-009). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Regression passed and missing sender mutation detected.

### TEST-GEN-685

A failed replace leaves the original file intact and stops folder provisioning

Previous label `TC-F09-005`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009). Related records [VER-GEN-009](../verification/README.md#ver-gen-009). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Regression passed.

### TEST-GEN-686

A change to the file during confirmation is preserved and setup asks the user to retry

Previous label `TC-F09-006`. Requirements [REQ-GEN-009](../requirements/README.md#req-gen-009) · [REQ-GEN-109](../requirements/README.md#req-gen-109). Related records [VER-GEN-009](../verification/README.md#ver-gen-009). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Regression passed and concurrent edit mutation detected.

### TEST-GEN-775

UTC strings, explicit offsets, epochs and missing values preserve the intended timestamps

Previous label `TC-F13-015`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-GEN-801

Both numeric and text workbook columns retain the full four-, five- and six-digit indexes

Previous label `TC-F15-001`. Requirements [REQ-GEN-015](../requirements/README.md#req-gen-015). Related records [VER-GEN-015](../verification/README.md#ver-gen-015). Source [test-PurpleAir_IDRange.R](../../tests/testthat/test-PurpleAir_IDRange.R). Recorded status. Regression passed.

### TEST-GEN-841

A direct Qualtrics helper call reaches exactly one intercepted POST in a fresh session

Previous label `TC-F17-001`. Requirements [REQ-GEN-017](../requirements/README.md#req-gen-017). Related records [VER-GEN-017](../verification/README.md#ver-gen-017). Recorded status. Clean-session probe passed.

### TEST-GEN-842

All three archive writers produce the expected filenames for April 1–30 from a May 1 input

Previous label `TC-F17-002`. Requirements [REQ-GEN-017](../requirements/README.md#req-gen-017). Related records [VER-GEN-017](../verification/README.md#ver-gen-017). Recorded status. Clean-session probe passed.

### TEST-GEN-843

With `stats` and `utils` unattached, CSV creation and survey choice naming succeed and readings of 10, 20 and 30 yield quartiles of 15, 20 and 25

Previous label `TC-F17-003`. Requirements [REQ-GEN-017](../requirements/README.md#req-gen-017). Related records [VER-GEN-017](../verification/README.md#ver-gen-017). Recorded status. Clean-session probe passed.

### TEST-GEN-844

Both instant templates apply the expected colors to the synthetic completeness values, and report knitting includes the expected monthly and analytical content

Previous label `TC-F17-004`. Requirements [REQ-GEN-017](../requirements/README.md#req-gen-017). Related records [VER-GEN-017](../verification/README.md#ver-gen-017). Recorded status. Template probes passed.

### TEST-GEN-845

The dependency audit finds no unresolved function lookup or missing dependency declaration or export in package functions and report and vignette R chunks

Previous label `TC-F17-005`. Requirements [REQ-GEN-017](../requirements/README.md#req-gen-017). Related records [VER-GEN-017](../verification/README.md#ver-gen-017). Recorded status. Static audit passed.

### TEST-GEN-846

The original R 4.4.2 baseline satisfied all declared R and package version constraints in the installed runtime and test dependency graph. See [VER-GEN-313](../verification/README.md#ver-gen-313) for verification of the R 4.4.0 floor.

Previous label `TC-F17-006`. Requirements [REQ-GEN-117](../requirements/README.md#req-gen-117). Related records [VER-GEN-017](../verification/README.md#ver-gen-017). Recorded status. Version constraint scan passed.

### TEST-GEN-861

All six defaults resolve outside the checkout. A selected folder with one matching template overrides that file and uses bundled files for the other reports.

Previous label `TC-F18-001`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018). Related records [VER-GEN-018](../verification/README.md#ver-gen-018). Source [test-Report_TemplatePaths.R](../../tests/testthat/test-Report_TemplatePaths.R). Recorded status. Regression passed.

### TEST-GEN-862

Setup saves a path with spaces and an apostrophe, preserves the saved path when a change is declined, and clears it when the user selects bundled defaults.

Previous label `TC-F18-002`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018). Related records [VER-GEN-018](../verification/README.md#ver-gen-018). Source [test-Report_TemplatePaths.R](../../tests/testthat/test-Report_TemplatePaths.R). Recorded status. Regression passed.

### TEST-GEN-863

The renderer stages bundled inputs and writes output outside the library. Custom inputs retain their own location.

Previous label `TC-F18-003`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018) · [REQ-ANL-202](../requirements/README.md#req-anl-202). Related records [VER-GEN-018](../verification/README.md#ver-gen-018). Source [test-Report_TemplatePaths.R](../../tests/testthat/test-Report_TemplatePaths.R). Recorded status. Regression passed. Passed Windows unit and installed render checks.

### TEST-GEN-864

Explicit paths bypass default lookup and reach both analysis renders. With a relative upload root, check the exact paths for both reports under `CSV/Analysis-Report/YYYY-MM/`. A file at the month path must prevent rendering and keep its contents.

Previous label `TC-F18-004`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018) · [REQ-ANL-201](../requirements/README.md#req-anl-201). Related records [VER-GEN-018](../verification/README.md#ver-gen-018). Source [test-Report_TemplatePaths.R](../../tests/testthat/test-Report_TemplatePaths.R). Recorded status. Regression passed. Passed offline White-box regression.

The Analysis Report closeout replay passed all eight assertions, including the blocked May path and file preservation. [VER-ANL-029](../verification/README.md#ver-anl-029)

### TEST-GEN-881

TEST-GEN-881 exercises both exported email helpers and inspects the JSON produced by the real httr2 serializer before network I/O. The expected `to` values are flat arrays for one address, two addresses and a named address vector. The named-vector case checks that R names do not become keys in the JSON. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email)

Previous label `TC-F19-001`. Requirements [REQ-GEN-019](../requirements/README.md#req-gen-019). Related records [VER-GEN-019](../verification/README.md#ver-gen-019). Source [test-Helper_Email.R](../../tests/testthat/test-Helper_Email.R). Recorded status. Offline serialization passed.

### TEST-GEN-882

TEST-GEN-882 injects HTTP 200 responses for full acceptance, a partial rejection, a positive count with no failure details, and failure details with no count. The helper must preserve the accepted response and raise an error with available counts and details for the other cases. TEST-GEN-883 runs both Qualtrics report entry points against scratch logs. Complete and partial rejections must leave the logs at `RetrieveResponse`. Full acceptance must append `SendReport`. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email)

Previous label `TC-F19-002`. Requirements [REQ-GEN-119](../requirements/README.md#req-gen-119). Related records [VER-GEN-019](../verification/README.md#ver-gen-019). Source [test-Helper_Email.R](../../tests/testthat/test-Helper_Email.R). Recorded status. Offline response regression passed.

### TEST-GEN-883

TEST-GEN-882 injects HTTP 200 responses for full acceptance, a partial rejection, a positive count with no failure details, and failure details with no count. The helper must preserve the accepted response and raise an error with available counts and details for the other cases. TEST-GEN-883 runs both Qualtrics report entry points against scratch logs. Complete and partial rejections must leave the logs at `RetrieveResponse`. Full acceptance must append `SendReport`. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email)

Previous label `TC-F19-003`. Requirements [REQ-GEN-119](../requirements/README.md#req-gen-119). Related records [VER-GEN-019](../verification/README.md#ver-gen-019). Recorded status. Offline workflow reproduction passed.

### TEST-GEN-907

The entry points reject invalid or future dates and refuse to render historical reports without saved data. Instant reports use the preceding month for both explicit and default reference dates and stop before calling live providers when their archive is unavailable.

Previous label `TC-F20-007`. Requirements [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Workflow_Dates.R](../../tests/testthat/test-Workflow_Dates.R). Recorded status. Offline regression passed.

### TEST-GEN-909

A real workbook with headers on row 2 and valid data on rows 3, 100 and 101 passes schema validation. The device, reference and host IDs in all three rows survive interior blanks and the former row cap.

Previous label `TC-F20-009`. Requirements [REQ-GEN-220](../requirements/README.md#req-gen-220). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Recorded status. Offline regression passed.

### TEST-GEN-910

The sole data row on Excel row 1101 retains its text IDs in all four readers. The default 1,000-row type-inference scan otherwise reads its cells as missing.

Previous label `TC-F20-010`. Requirements [REQ-GEN-220](../requirements/README.md#req-gen-220). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Recorded status. Offline regression passed.

### TEST-GEN-911

**Skipped midnight at a month boundary. White-box unit regression.** Nepal moved from UTC+05:30 to UTC+05:45 on January 1, 1986. December ends at 23:59:59 local time and January begins at 00:15 local time, or December 31 at 18:30 UTC. February begins at January 31 at 18:15 UTC. The January window contains 744 UTC hourly timestamps from December 31 at 19:00 through January 31 at 18:00. Use both calendar dates and date strings with the session in Pacific/Auckland. An error, invalid bound, wrong offset, or lost UTC hour fails the test. [IANA Asia rules](https://github.com/eggert/tz/blob/2025b/asia#L2828-L2832) · [test-Helper_Time.R](../../tests/testthat/test-Helper_Time.R) · [REQ-GEN-301](../requirements/README.md#req-gen-301) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [BUG-GEN-118](../known_bugs_and_findings/README.md#bug-gen-118) · [VER-GEN-311](../verification/README.md#ver-gen-311)

### TEST-GEN-912

**Repeated midnight at a month boundary. White-box unit regression.** In Havana, the first midnight on November 1, 2020 used UTC−04:00. The clock then repeated midnight at UTC−05:00. October's exclusive end and November's start must equal the first midnight. November ends at December 1 00:00 UTC−05:00 and contains 721 UTC hourly timestamps. Choosing the second midnight drops an hour. [IANA Cuba rules](https://github.com/eggert/tz/blob/2025b/northamerica#L3103-L3110) · [test-Helper_Time.R](../../tests/testthat/test-Helper_Time.R) · [REQ-GEN-301](../requirements/README.md#req-gen-301) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [BUG-GEN-118](../known_bugs_and_findings/README.md#bug-gen-118) · [VER-GEN-311](../verification/README.md#ver-gen-311)

### TEST-GEN-913

**Installed package across operating systems. Black-box integration check.** Build and check a source tarball using current R on Windows, macOS, and Linux, with an additional Linux check at R 4.4.0. The installed core suite must pass with the declared R dependencies and synthetic service boundaries. PDF-enabled runs must also pass the monthly issue carry-forward and the weekly report-and-send checks. The weekly PDF uses an upload folder with spaces. The CRAN profile skips the two real PDF cases. [Workflow](../../.github/workflows/R-CMD-check.yaml) · [REQ-GEN-320](../requirements/README.md#req-gen-320) · [TEST-MQL-244](#test-mql-244) · [TEST-WQL-668](#test-wql-668) · [VER-GEN-311](../verification/README.md#ver-gen-311) · [VER-GEN-313](../verification/README.md#ver-gen-313)

## download

Use fixed UTC boundaries, scratch records and upload roots, scoped credentials, and local HTTP fixtures. For incomplete downloads, use the approved completion and automation rules. The scratch PurpleAir confirmation cases have two synthetic IDs, two frequencies and a prior March row. The Clarity confirmation replay returns a valid sensor and reference at one frequency and fails the other three requests, allowing positive and negative confirmation to reach the same decision point. Cover unlisted, listed but ineligible, and eligible Clarity IDs separately so warnings can be matched to the exact device classification. [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-DNL-103](../requirements/README.md#req-dnl-103) · [TEST-DNL-566](#test-dnl-566) · [TEST-DNL-567](#test-dnl-567) · [TEST-DNL-951](#test-dnl-951) · [VER-DNL-305](../verification/README.md#ver-dnl-305)

### TEST-DNL-001

**Calendar helpers.**

For `previous_month_bounds()` and `get_last_month_hours()`, assert an ordinary February has 672 UTC hours and leap February 2024 has 696. For reference date `2024-03-31`, expect the last day `2024-02-29` and, with `nextMonth = TRUE`, the end `2024-03-01T00:00:00Z`. Test the timestamp, date-string and POSIXct forms and a January rollover. For March 2026, verify the independently computed durations of 743 hours in New York and 744 hours in UTC. Pin a clock for `checked_workflow_date()` and test a future day and an invalid date. This detects using a fixed month length, the wrong year, or a machine-local clock. [Month bounds](../../man/previous_month_bounds.Rd) · [Hour counts](../../man/get_last_month_hours.Rd)

Unit plan. Previous label `UT-001`. Requirements [REQ-GEN-301](../requirements/README.md#req-gen-301) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Relevant test code [test-Helper_Time.R](../../tests/testthat/test-Helper_Time.R).

### TEST-DNL-002

**Timestamp instants and display.**

For `format_timestamp()`, `format_report_time()`, `report_time()` and `convert_to_time()`, use named source/target zones and explicit instants where defined by the interface. `2025-01-15T12:00:00Z` is `2025-01-15T07:00:00-05:00` in New York because the winter offset is five hours. Assert both the displayed string and instant. Use distinct `-04:00`/`-05:00` fall-back instants and the Unix epoch zero to check parsing. Cover fixed-offset aliases, invalid zone names, and explicitly formatted timezone-less input in the documented parse zone. Check that `report_template_params()` forwards timezone only to templates that declare it, using two minimal YAML files. This detects a correct-looking string that represents a different instant. [Format help](../../man/format_timestamp.Rd) · [BUG-DNL-101](../known_bugs_and_findings/README.md#bug-dnl-101) · [BUG-DNL-111](../known_bugs_and_findings/README.md#bug-dnl-111)

Unit plan. Previous label `UT-002`. Requirements [REQ-DNL-302](../requirements/README.md#req-dnl-302) · [REQ-DNL-303](../requirements/README.md#req-dnl-303) · [REQ-GEN-213](../requirements/README.md#req-gen-213). Source [test-Helper_Time.R](../../tests/testthat/test-Helper_Time.R).

### TEST-DNL-004

**Archive readers and sensor identifiers.**

Use `normalize_purpleair_sensor_ids()` and `purpleair_id_from_filename()` with literal `1000`, `12345`, `123456`, `999999`, and rejected `999`, `1000000`, `1234.5` and `12A4`. Include both supported standard and legacy filenames. Put unrelated digits in the site or owner token. For each provider archive reader, create just the two literal daily/hourly files needed for a known month, plus a distinct decoy. Assert exact keys and readings by frequency and use the documented behavior when required columns are absent. This detects prefix matching, host-dependent date inputs and swapped frequency results. [BUG-GEN-015](../known_bugs_and_findings/README.md#bug-gen-015) · [Clarity reader help](../../man/load_clarity_data_from_archive.Rd) · [PurpleAir reader help](../../man/load_purple_air_data_from_archive.Rd)

Unit plan. Previous label `UT-004`. Requirements [REQ-GEN-015](../requirements/README.md#req-gen-015) · [REQ-DNL-320](../requirements/README.md#req-dnl-320). Relevant test code [test-Helper_File.R](../../tests/testthat/test-Helper_File.R).

### TEST-DNL-005

**Clarity HTTP helpers.**

Inspect captured `POST` bodies for distinct device and organization requests, including caller-provided dates and frequencies. Feed local responses to `clarity_poll_report_status()` and the single-device and organization callers to cover pending then success, terminal failure, missing ID or first URL, malformed status, an unavailable CSV, and exhaustion after the documented 50 checks. Stub delays. Check that a valid first URL is used and that additional URLs raise a warning. Check the status and CSV fetch helpers with controlled response bodies. This detects wrong request selection, unconditional success, and the wrong URL or failure context. [BUG-DNL-007](../known_bugs_and_findings/README.md#bug-dnl-007)

Unit plan. Previous label `UT-005`. Requirements [REQ-DNL-306](../requirements/README.md#req-dnl-306) · [REQ-DNL-007](../requirements/README.md#req-dnl-007). Source [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R) · [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R).

### TEST-DNL-006

**Clarity splitting and export.**

Create three literal input rows representing an eligible device, a tracked reference, and an untracked reference. Assert exact membership for both splitters. Exercise the documented no-match reference outcome separately from the monthly completion decision. Verify the device and reference writer filenames and CSV contents for dates `2024-03-02` and `2024-03-31`. The ranges must be `20240201-20240229` and `240201-240229` respectively for the device and reference naming conventions, for either reference date. Assert the documented sensor error-file behavior for missing data and track the reference writer's missing-ID contract. This detects station misrouting, an error row used as a grouping key, and month arithmetic dependent on the reference day. [Split help](../../man/split_clarity_reference_data_by_datasource.Rd) · [Device file help](../../man/save_clarity_aq_to_csv.Rd) · [Reference file help](../../man/save_clarity_aq_reference_to_csv.Rd)

Unit plan. Previous label `UT-006`. Requirements [REQ-DNL-304](../requirements/README.md#req-dnl-304) · [REQ-DNL-305](../requirements/README.md#req-dnl-305) · [REQ-GEN-004](../requirements/README.md#req-gen-004). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R).

### TEST-DNL-007

**PurpleAir HTTP helpers.**

Capture the full ID, requested fields, `show_only` list, timestamps and average passed by the history and status helpers. Replay tiny valid JSON `fields`/`data` arrays with two rows containing distinct PM fields, a null and a true zero. Assert literal values, columns and time conversion. Exercise empty histories, mismatch between fields and row lengths, and a failed status or transport. Use the documented error where specified and track unclear malformed-response outcomes as open. This detects values shifted to the wrong measurement column or missingness flattened into zero. [PurpleAir helper contracts](../../man/get_single_sensor_data_custom.Rd) · [Status help](../../man/get_multi_sensors_status.Rd)

Unit plan. Previous label `UT-007`. Requirements [REQ-DNL-307](../requirements/README.md#req-dnl-307). Source [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R).

### TEST-DNL-008

**PurpleAir export.**

Check `save_aq_to_csv()` using a tiny table with a full sensor ID and literal names for hourly and daily output. For dates `2024-03-02` and `2024-03-31`, the same filename prefix `20240201-20240229` is expected. Use separate scratch directories, verify the contents and documented `NULL` error file, and exercise a missing destination. This detects incorrectly dated filenames and misplaced error placeholders. [Writer help](../../man/save_aq_to_csv.Rd) · [BUG-DNL-102](../known_bugs_and_findings/README.md#bug-dnl-102)

Unit plan. Previous label `UT-008`. Requirements [REQ-DNL-305](../requirements/README.md#req-dnl-305) · [REQ-DNL-321](../requirements/README.md#req-dnl-321). Relevant test code [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R).

### TEST-DNL-101

**Offline test configuration.**

Run the Clarity and PurpleAir replay files individually, together, and in the ordinary suite in fresh sessions. Cover the declared minimum R version and record dependency versions. Use tracked, sanitized fixtures, explicit dummy configuration, and scratch roots. In `TEST-DNL-906`, scope the missing key to an explicit empty value and pin the clock so the completed and failed periods stay distinct. Require each expected request to reach its local match, and exercise an unmatched request that fails locally. Confirm compatible assertions regardless of file order and restored configuration after each case. This exposes private-file or attached-package dependencies, a live fallback and fixture-path leakage. Reuse the existing runner and its filter argument when implementing. [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016) · [BUG-GEN-017](../known_bugs_and_findings/README.md#bug-gen-017) · [TEST-GEN-903](#test-gen-903) · [BUG-DNL-107](../known_bugs_and_findings/README.md#bug-dnl-107)

Integration plan. Previous label `IT-001`. Requirements [REQ-DNL-016](../requirements/README.md#req-dnl-016) · [REQ-GEN-017](../requirements/README.md#req-gen-017) · [REQ-GEN-117](../requirements/README.md#req-gen-117) · [REQ-DNL-410](../requirements/README.md#req-dnl-410). Relevant test code [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R) · [test-Download_PurpleAir.R](../../tests/testthat/test-Download_PurpleAir.R) · [test-Workflow_Dates.R](../../tests/testthat/test-Workflow_Dates.R).

### TEST-DNL-102

**Clarity download to archive.**

Invoke `save_clarity_to_csv()` with a fixed date and an explicitly selected workbook containing two Clarity devices in one organization and one reference station. Give each distinct provider values and add an untracked station to the response. Use real POST construction, status parsing, reference/device splitting, CSV writing and archive loading. Two tracked devices times two frequencies gives four device files. One reference times two frequencies gives two reference files. Check the full filename set, one or two literal rows per output, correct ID, period, raw/value columns and metadata-specific labels. Load the sensor files with `load_clarity_data_from_archive()` and inspect the reference files separately. Expect one completion row for the month and an untouched decoy root. This detects selecting the default workbook, mixing station IDs, swapping hourly and daily values, or writing a CSV the consumer cannot read.

Integration plan. Previous label `IT-002`. Requirements [REQ-DNL-401](../requirements/README.md#req-dnl-401) · [REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-DNL-408](../requirements/README.md#req-dnl-408). Relevant test code [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R).

### TEST-DNL-103

**PurpleAir download to archive.**

Use two public sensor IDs such as `12345` and `123456` with distinct site labels, distinct readings and a private decoy in the workbook. Replay the four valid `/history` responses for the two sensors and averages `60` and `1440`, with the real parser and CSV writes. Expect the exact four filenames, full IDs when reloading, and the literal temperatures, humidities and PM fields supplied for each frequency. Include a genuine zero and a missing value in different readings and check both survive according to the file schema. Expect one completion row. This detects incorrect eligibility, ID truncation, daily/hourly mixups, or column/measurement loss.

Integration plan. Previous label `IT-003`. Requirements [REQ-DNL-402](../requirements/README.md#req-dnl-402) · [REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-GEN-015](../requirements/README.md#req-gen-015) · [REQ-DNL-408](../requirements/README.md#req-dnl-408). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R) · [test-Download_PurpleAir.R](../../tests/testthat/test-Download_PurpleAir.R).

### TEST-DNL-104

**Month boundaries at the provider request.**

Use reference date `2024-03-02`. A leap February begins `2024-02-01T00:00:00Z` and the exclusive end is `2024-03-01T00:00:00Z`. It has 29 × 24 = 696 UTC hours. Capture the actual Clarity POST body and PurpleAir history query at the HTTP boundary and check the exact instants for both frequencies. In separate archive assertions, expect filenames and directories to end on `2024-02-29`. A run for `2024-03-31` in a fresh root must select the same month, request bounds and archive names. This detects substituting a calendar day or last second for the exclusive endpoint, applying a report timezone to a UTC download, or selecting different results within the same reference month. [Clarity v2 request parameters](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters) · [PurpleAir v1 history dates](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623)

Integration plan. Previous label `IT-004`. Requirements [REQ-DNL-403](../requirements/README.md#req-dnl-403) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Source [test-Qualtrics_Monthly_RetrieveSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_RetrieveSurvey.R).

### TEST-DNL-105

**Clarity failure and recovery.**

Seed a prior month in the real log. Replay a successful report and a terminal failure or an unavailable report CSV. Check the report ID, failed organization and frequency, and that requests finish before the prompt. Declining preserves the prior log bytes and archive. Accepting saves the available sensor and reference CSVs and appends one completion row. A repeat after completion skips the provider. The focused poll-budget and multi-URL tests cover the report retrieval policies. [BUG-DNL-007](../known_bugs_and_findings/README.md#bug-dnl-007) · [REQ-DNL-003](../requirements/README.md#req-dnl-003)

For a nonempty report with valid IDs, replay a missing tracked sensor and measurements requiring QA/QC. Preserve the available values, write the missing-sensor error CSV, and record completion. The archive reader must return the available readings with the same IDs, timestamps, and values. [REQ-DNL-405](../requirements/README.md#req-dnl-405)

Integration plan. Previous label `IT-005`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R).

### TEST-DNL-106

**PurpleAir failure and recovery.**

Replay a failed history request, such as an empty history or a persistent HTTP 429, and valid responses for the other requests. Check that the reported sensor and frequency identify the failure. Declining writes no CSVs or log entry and permits a healthy retry. Accepting archives the successful histories and appends one completion row. Verify the archived rows against the provider fixtures and confirm that the next run skips the month. [REQ-DNL-003](../requirements/README.md#req-dnl-003)

Integration plan. Previous label `IT-006`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Relevant test code [test-Download_PurpleAir_Failures.R](../../tests/testthat/test-Download_PurpleAir_Failures.R).

### TEST-DNL-321

New York is five hours behind UTC in January. `12:00Z` displays as `07:00-05:00`. This detects applying the display timezone during parsing.

White-box. Previous label `UT-002a`. Requirements [REQ-DNL-302](../requirements/README.md#req-dnl-302). Related records [VER-DNL-301](../verification/README.md#ver-dnl-301) · [TEST-DNL-002](#test-dnl-002). Source [test-Helper_Time.R](../../tests/testthat/test-Helper_Time.R). Recorded status. White-box regression passed.

### TEST-DNL-322

On November 2, 2025, `05:30Z` and `06:30Z` are two distinct instants that both display as `01:30` in New York. Their offsets are `-04:00` and `-05:00`. This detects shifting either instant or conflating the repeated hour.

White-box. Previous label `UT-002b`. Requirements [REQ-DNL-302](../requirements/README.md#req-dnl-302). Related records [VER-DNL-301](../verification/README.md#ver-dnl-301) · [TEST-DNL-002](#test-dnl-002). Source [test-Helper_Time.R](../../tests/testthat/test-Helper_Time.R). Recorded status. White-box regression passed.

### TEST-DNL-351

Inspect the request for one specified datasource at the HTTP boundary. The Clarity v2 contract calls for a POST with `report = "datasource-measurements"`, the supplied organization and time window, and a datasource ID array. This detects widening a device request to the organization or changing the requested intervals. [Clarity API contract](https://api-docs.clarity.io/v2/measurements/report-request.html#datasource-parameters)

White-box. Previous label `UT-005a`. Requirements [REQ-DNL-306](../requirements/README.md#req-dnl-306). Related records [VER-DNL-302](../verification/README.md#ver-dnl-302) · [TEST-DNL-005](#test-dnl-005). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R). Recorded status. White-box regression passed.

### TEST-DNL-352

Feed a header-only frame and a report with a blank ID after a valid row through the historical download helper. Expect distinct errors naming the report. This detects returning invalid data for downstream archive filtering.

White-box. Previous label `UT-005b`. Requirements [REQ-DNL-318](../requirements/README.md#req-dnl-318). Related records [VER-DNL-303](../verification/README.md#ver-dnl-303) · [TEST-DNL-005](#test-dnl-005). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. White-box regression passed and detected a first-row-only mutation.

### TEST-DNL-361

A March 31, 2024 run archives February 1 through February 29. The literal filename prefixes use four-digit years for sensors and two-digit years for Clarity references. This detects subtracting a month from the run day before identifying the calendar month.

White-box. Previous label `UT-006a`. Requirements [REQ-DNL-305](../requirements/README.md#req-dnl-305). Related records [VER-DNL-301](../verification/README.md#ver-dnl-301) · [TEST-DNL-006](#test-dnl-006). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R). Recorded status. White-box regression passed.

### TEST-DNL-362

Pass `NULL` as the direct reference writer's data input. The user requires an error that explains the missing reference data. The filename requires a datasource ID, so the scratch directory must remain empty. This detects a low-level error during ID extraction or an unusable archive file.

White-box. Previous label `UT-006b`. Requirements [REQ-DNL-318](../requirements/README.md#req-dnl-318). Related records [VER-DNL-303](../verification/README.md#ver-dnl-303) · [TEST-DNL-006](#test-dnl-006). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R). Recorded status. White-box regression passed.

### TEST-DNL-363

Pass a zero-row table, a table without the ID column, and tables with missing IDs after a valid first row. Expect the corresponding validation errors and an empty output directory. This detects assuming that the first ID makes every row usable.

White-box. Previous label `UT-006c`. Requirements [REQ-DNL-318](../requirements/README.md#req-dnl-318). Related records [VER-DNL-303](../verification/README.md#ver-dnl-303) · [TEST-DNL-006](#test-dnl-006). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R). Recorded status. White-box regression passed and detected a first-row-only mutation.

### TEST-DNL-371

The status helper contract specifies requested sensor fields and conversion of missing values to `NA`. A synthetic response provides full IDs `123456` and `12345` in the reverse of request order. Their humidity and temperature pairs are `(48, 70)` and `(null, 0)`. Check exact IDs and compare readings by ID to detect row misassociation, column shifts, or converting missing measurements and zeros to the same value. [Status helper contract](../../man/get_multi_sensors_status.Rd)

Black-box. Previous label `UT-007a`. Requirements [REQ-DNL-307](../requirements/README.md#req-dnl-307). Related records [VER-DNL-302](../verification/README.md#ver-dnl-302) · [TEST-DNL-007](#test-dnl-007). Source [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R). Recorded status. Black-box regression passed.

### TEST-DNL-372

Inspect the decoded `show_only` query value at the HTTP boundary. Numeric and character ID vectors and the instant report caller's prejoined string must send the same single value `12345,123456`. This detects a dropped ID or repeated query keys. [Query contract](https://mazamascience.github.io/AirSensor2/reference/PurpleAir_getSensorsData.html) · [Instant report caller](../../R/Report_GeneratePurpleAir.R#L128)

White-box. Previous label `UT-007b`. Requirements [REQ-DNL-307](../requirements/README.md#req-dnl-307). Related records [VER-DNL-302](../verification/README.md#ver-dnl-302) · [TEST-DNL-007](#test-dnl-007). Source [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R). Recorded status. White-box regression passed and detected a dropped-ID mutation.

### TEST-DNL-373

Request hourly history for sensor `123456` with explicit UTC epoch bounds. The synthetic reply provides February 1, 2024, at `00:00Z` and `01:00Z`, with distinct humidity, ALT PM2.5 and ATM PM2.5 values. Match values by field name and retain a numeric zero and one JSON null as `NA`. This detects ID truncation, changed query bounds or averaging, shifted times and scrambled measurements. [History helper contract](../../man/get_single_sensor_data_custom.Rd)

White-box. Previous label `UT-007c`. Requirements [REQ-DNL-307](../requirements/README.md#req-dnl-307). Related records [VER-DNL-302](../verification/README.md#ver-dnl-302) · [TEST-DNL-007](#test-dnl-007). Source [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R). Recorded status. White-box regression passed.

### TEST-DNL-381

A March 31, 2024 run archives February 1 through February 29. The literal filename prefixes use four-digit years for sensors and two-digit years for Clarity references. This detects subtracting a month from the run day before identifying the calendar month.

White-box. Previous label `UT-008a`. Requirements [REQ-DNL-305](../requirements/README.md#req-dnl-305). Related records [VER-DNL-301](../verification/README.md#ver-dnl-301) · [TEST-DNL-008](#test-dnl-008). Source [test-Download_HelperPurpleAir.R](../../tests/testthat/test-Download_HelperPurpleAir.R). Recorded status. White-box regression passed.

### TEST-DNL-441

Inspect the real outgoing Clarity request at the HTTP boundary. Both frequencies send February 1, 2024 at midnight UTC as the inclusive start and March 1, 2024 at midnight UTC as the exclusive end. This detects using the last second of February as the request endpoint. [Provider contract](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters)

White-box. Previous label `IT-004a`. Requirements [REQ-DNL-403](../requirements/README.md#req-dnl-403). Related records [VER-DNL-301](../verification/README.md#ver-dnl-301) · [TEST-DNL-104](#test-dnl-104). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R). Recorded status. White-box regression passed.

### TEST-DNL-442

Run PurpleAir for March 2 and March 31, 2024. The real hourly and daily history queries must include February 1 at midnight UTC and exclude March 1 at midnight UTC. CSV filenames must end the date range on February 29 and the completion log must use February 1. This detects day-of-run dependence or confusing an exclusive request end with an inclusive archive date. [PurpleAir history contract](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623)

White-box. Previous label `IT-004b`. Requirements [REQ-DNL-403](../requirements/README.md#req-dnl-403). Related records [VER-DNL-301](../verification/README.md#ver-dnl-301) · [TEST-DNL-104](#test-dnl-104). Source [test-Download_PurpleAir.R](../../tests/testthat/test-Download_PurpleAir.R). Recorded status. White-box integration passed.

### TEST-DNL-451

Run the Clarity monthly entry point unattended through the real report retrieval and CSV parser. A header-only CSV and a CSV with one valid row followed by a missing ID must produce report-specific failure messages. Both archives stay empty and the existing log row stays byte-for-byte intact. This detects filtering an invalid row out and marking the download complete.

White-box. Previous label `IT-005a`. Requirements [REQ-DNL-405](../requirements/README.md#req-dnl-405) · [REQ-DNL-318](../requirements/README.md#req-dnl-318). Related records [VER-DNL-303](../verification/README.md#ver-dnl-303) · [TEST-DNL-105](#test-dnl-105). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R). Recorded status. Offline regression passed.

### TEST-DNL-452

**Partial Clarity download to archive.**

A real scratch workbook tracks `D_A` and `D_B`. The synthetic hourly CSV reports two `D_A` observations with PM2.5 values of blank and `8.25` and NO₂ values of `-2.5` and `0`. Run the real download, archive writer, and archive reader. The observations must reload unchanged, the archive must contain a missing-sensor error CSV for `D_B`, and the completion log must record February once. Repeating the request for February must honor the completion entry. This detects rejecting a partial report or stripping QA inputs during ingestion.

White-box. Previous label `IT-005b`. Requirements [REQ-DNL-405](../requirements/README.md#req-dnl-405). Related records [VER-DNL-303](../verification/README.md#ver-dnl-303) · [TEST-DNL-105](#test-dnl-105). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R). Recorded status. White-box integration passed and detected NO2 clamping.

### TEST-DNL-561

One daily failure prompts once after four requests. Declining saves nothing. Detects Daily failure bypasses confirmation.

Previous label `TC-F03-001`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_PurpleAir_Failures.R](../../tests/testthat/test-Download_PurpleAir_Failures.R). Recorded status. Offline regression passed.

### TEST-DNL-562

One hourly failure is reported without prompting or writing in an unattended run. Detects Unattended run accepts incomplete data.

Previous label `TC-F03-002`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_PurpleAir_Failures.R](../../tests/testthat/test-Download_PurpleAir_Failures.R). Recorded status. Offline regression passed.

### TEST-DNL-563

Failures at both frequencies produce both labels and one prompt. Detects Failure reporting drops one frequency.

Previous label `TC-F03-003`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_PurpleAir_Failures.R](../../tests/testthat/test-Download_PurpleAir_Failures.R). Recorded status. Offline regression passed.

### TEST-DNL-564

Decline, retry successfully, then skip the completed month. Detects Premature or duplicate completion.

Previous label `TC-F03-004`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_PurpleAir_Failures.R](../../tests/testthat/test-Download_PurpleAir_Failures.R). Recorded status. Offline regression passed.

### TEST-DNL-565

Full success appends one completion row without a prompt. Detects Prompt or guard blocks a successful archive.

Previous label `TC-F03-005`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_PurpleAir_Failures.R](../../tests/testthat/test-Download_PurpleAir_Failures.R). Recorded status. Offline regression passed.

### TEST-DNL-566

Replay seven available and one empty PurpleAir sensor history per frequency. Answer `Y` after checking zero CSVs and rows, then verify 14 CSVs against the provider fixtures and one completion row. Detects Archives written before approval, failed histories exported, or approval ignored.

Previous label `TC-F03-006`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_PurpleAir.R](../../tests/testthat/test-Download_PurpleAir.R). Recorded status. Offline regression passed.

### TEST-DNL-567

Return hourly rows for `D_A` and `D_REFERENCE` only, with the other three Clarity requests failing. Confirm all four requests precede the prompt. `N` leaves no CSVs and no log row, `Y` writes the two hourly CSVs and a log row, and `Y` after four failures writes only a log row. Detects Early exit loses available reports, premature writes, or incorrect completion.

Previous label `TC-F03-007`. Requirements [REQ-DNL-003](../requirements/README.md#req-dnl-003). Related records [VER-DNL-003](../verification/README.md#ver-dnl-003). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R). Recorded status. Offline regression passed.

### TEST-DNL-583

Reference splitter keeps R_B explicitly, R_A by default. Detects splitter uses environment instead of selected workbook.

Previous label `TC-F04-003`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Historical run. Regression passed. Later workflow and suite evidence is in [VER-GEN-004](../verification/README.md#ver-gen-004) and [VER-DNL-016](../verification/README.md#ver-dnl-016).

### TEST-DNL-584

Both download entry points select B after real validation. Detects validated folder not forwarded to metadata.

Previous label `TC-F04-004`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Recorded status. Regression passed before service boundary.

### TEST-DNL-588

Clarity download forwards B into reference splitting. Detects later reference selection loses the records argument.

Previous label `TC-F04-008`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Recorded status. Regression passed with API/export boundaries isolated.

### TEST-DNL-641

One URL prints the provider guide note and returns the first file without warning

Previous label `TC-F07-001`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Regression passed.

### TEST-DNL-642

Two URLs produce the note and one warning, and both retrieval entry points read only the first file

Previous label `TC-F07-002`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Regression passed and warning mutation detected.

### TEST-DNL-643

Provider-declared failure raises an error with report ID and provider reason in both entry points

Previous label `TC-F07-003`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Regression passed and missing detail mutation detected.

### TEST-DNL-644

Fifty pending responses exhaust the polling budget and raise an explicit timeout

Previous label `TC-F07-004`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Regression passed and timeout mutation detected.

### TEST-DNL-645

A successful job without a download URL, or a file fetch that fails, produces a report-specific error

Previous label `TC-F07-005`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Regression passed.

### TEST-DNL-646

Invalid status, failed poll request and missing report ID are identified at retrieval

Previous label `TC-F07-006`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Regression passed.

### TEST-DNL-647

An unattended monthly run reports the provider failure and preserves the completion log so the next invocation can try again

Previous label `TC-F07-007`. Requirements [REQ-DNL-007](../requirements/README.md#req-dnl-007). Related records [VER-DNL-007](../verification/README.md#ver-dnl-007). Source [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R). Recorded status. Offline regression passed.

### TEST-DNL-802

Both readers keep valid daily and hourly archive keys and reject invalid ID tokens, including files with a later numeric token

Previous label `TC-F15-002`. Requirements [REQ-GEN-015](../requirements/README.md#req-gen-015). Related records [VER-GEN-015](../verification/README.md#ver-gen-015). Source [test-PurpleAir_IDRange.R](../../tests/testthat/test-PurpleAir_IDRange.R). Recorded status. Regression passed.

### TEST-DNL-821

**Clarity replay without private configuration.**

Run the tracked Clarity fixtures and unchanged assertions without the ignored .RExtEnvTest. A source copy with the unused file read failed, and the corrected copy passed.

Previous label `TC-F16-001`. Requirements [REQ-DNL-016](../requirements/README.md#req-dnl-016). Related records [VER-DNL-016](../verification/README.md#ver-dnl-016). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R). Recorded status. Full suite passes without private DCF; existing warnings.

### TEST-DNL-822

**PurpleAir replay without private configuration.**

Run the tracked PurpleAir fixtures and unchanged assertions without the ignored .RExtEnvTest. A source copy with the unused file read failed, and the corrected copy passed.

Previous label `TC-F16-002`. Requirements [REQ-DNL-016](../requirements/README.md#req-dnl-016). Related records [VER-DNL-016](../verification/README.md#ver-dnl-016). Source [test-Download_PurpleAir.R](../../tests/testthat/test-Download_PurpleAir.R). Recorded status. Full suite passes without private DCF; existing warnings.

### TEST-DNL-906

A March reference date selects the February completion entry. An April reference selects a March failure entry and proceeds to API configuration checks. The default selects the month ending immediately before today in UTC. Future dates are rejected before configuration.

Previous label `TC-F20-006`. Requirements [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Workflow_Dates.R](../../tests/testthat/test-Workflow_Dates.R). Recorded status. Offline regression passed.

### TEST-DNL-951

**Warn once for unlisted Clarity IDs.**

The scratch workbook includes eligible and ineligible listed IDs. Repeated unlisted sensor rows and an unlisted reference produce one warning with both IDs. The listed ineligible monitor is omitted from it. The only eligible sensor CSV retains its reading, no reference CSV is written, and April is logged complete.

Previous label `TC-CLARITY-TRACKING-001`. Requirements [REQ-DNL-200](../requirements/README.md#req-dnl-200). Related records [VER-DNL-305](../verification/README.md#ver-dnl-305). Source [test-Download_Clarity.R](../../tests/testthat/test-Download_Clarity.R). Recorded status. Offline regression passed.

### TEST-DNL-952

**No tracked Clarity reference matches.**

Pass one nonmatching observation to the reference splitter. Expect an empty list.

Previous label `TC-CLARITY-TRACKING-002`. Requirements [REQ-DNL-200](../requirements/README.md#req-dnl-200). Related records [VER-DNL-305](../verification/README.md#ver-dnl-305). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R). Recorded status. Offline regression passed.

### TEST-DNL-961

Environment `AUTO_REJECT` skips the prompt and writes nothing. Retrying with environment `AUTO_ACCEPT` writes the daily row and one April completion entry without prompting in a non-interactive session. Detects Ignores the environment setting, prompts during automation, or loses the partial data.

Previous label `TC-DL-MODE-001`. Requirements [REQ-DNL-103](../requirements/README.md#req-dnl-103). Related records [VER-DNL-306](../verification/README.md#ver-dnl-306). Source [test-Download_Mode.R](../../tests/testthat/test-Download_Mode.R). Recorded status. Offline regression passed.

### TEST-DNL-962

With environment `AUTO_ACCEPT`, an explicit `AUTO_REJECT` leaves the prior log and archive alone. Explicit interactive `MANUAL` prompts once before saving. Detects Environment takes precedence over the argument or manual confirmation is bypassed.

Previous label `TC-DL-MODE-002`. Requirements [REQ-DNL-103](../requirements/README.md#req-dnl-103). Related records [VER-DNL-306](../verification/README.md#ver-dnl-306). Source [test-Download_Mode.R](../../tests/testthat/test-Download_Mode.R). Recorded status. Offline regression passed.

### TEST-DNL-963

When both requests succeed, `AUTO_REJECT` writes both CSVs and completes the month. Detects Reject mode suppresses valid data.

Previous label `TC-DL-MODE-003`. Requirements [REQ-DNL-103](../requirements/README.md#req-dnl-103). Related records [VER-DNL-306](../verification/README.md#ver-dnl-306). Source [test-Download_Mode.R](../../tests/testthat/test-Download_Mode.R). Recorded status. Offline regression passed.

### TEST-DNL-964

Both entry points reject invalid environment and argument values without provider calls, new CSVs, or a completion row. Detects Invalid configuration falls through to a valid mode or starts a download.

Previous label `TC-DL-MODE-004`. Requirements [REQ-DNL-103](../requirements/README.md#req-dnl-103). Related records [VER-DNL-306](../verification/README.md#ver-dnl-306). Source [test-Download_Mode.R](../../tests/testthat/test-Download_Mode.R). Recorded status. Offline regression passed.

### TEST-DNL-965

**Archive frequency after an upload folder rename.** Black-box offline integration regression. Write one daily CSV each for a Clarity sensor, a Clarity reference station, and a PurpleAir sensor. Use the actual CSV readers and mock only workbook metadata. Exercise both Instant Report archive readers and both monthly analysis loaders before and after renaming the upload root from `Archives` to `Hourly-Archives`. Both runs must return the specified daily IDs, the original daily filenames and PM2.5 value, and empty hourly data and label lists. [REQ-DNL-305](../requirements/README.md#req-dnl-305) · [VER-DNL-308](../verification/README.md#ver-dnl-308) · [Test code](../../tests/testthat/test-Analysis_CalculateMain.R)

### TEST-DNL-966

**Archive filename frequency positions.** White-box unit regression with hand-specified expected frequencies for current Clarity sensor, Clarity reference and PurpleAir filenames, including a custom PurpleAir suffix. Check legacy frequency prefixes, a single standalone token in another export filename, a substring without a frequency token, an ambiguous filename, and empty input. Include `Daily` and `Hourly` in other parts of the filenames and in parent folder names. [REQ-DNL-305](../requirements/README.md#req-dnl-305) · [VER-DNL-308](../verification/README.md#ver-dnl-308) · [Test code](../../tests/testthat/test-Helper_File.R)

## monthly_qualtrics

The header regressions use real temporary XLSX files with hand-written row-2 headings, two eligible sites, a private row and a short-code exclusion. The carry-forward regressions use literal incoming rows and all six monitor/reason combinations against a fixed April 2026 date. Compare entire tables and preserve classes and zero-row schema. The SOP acceptance cases use the current review cycle, public device checklist and prior-issue review in SOP F1c v5. [TEST-MQL-521](#test-mql-521) · [TEST-MQL-541](#test-mql-541) · [TEST-MQL-241](#test-mql-241) · [TEST-MQL-242](#test-mql-242) · [TEST-MQL-243](#test-mql-243) · [TEST-MQL-244](#test-mql-244)

### TEST-MQL-990

**Monthly Qualtrics case review and execution.**

Prepared 2026-12-12 against `dev` at `f5980bc`. The new unit cases, integration cases TEST-MQL-221 through TEST-MQL-234, and acceptance cases TEST-MQL-241 through TEST-MQL-243 passed offline. The original TEST-MQL-244 run failed the tracker assertion. The user later confirmed that resolved rows may remain in the issue log and closed BUG-MQL-204. [VER-MQL-301](../verification/README.md#ver-mql-301) · [VER-MQL-334](../verification/README.md#ver-mql-334) · [REQ-MQL-208](../requirements/README.md#req-mql-208)

The scan at `f53b16c` passed 45 offline unit cases. The later user confirmation covers the normal live monthly API workflow. The handoff tracks current integration replays and remaining empty-response checks. [VER-MQL-304](../verification/README.md#ver-mql-304) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [INFO-MQL-001](<../other information/README.md#info-mql-001>)

**Order and review for new integration cases.**

1. Review the existing monthly regressions and establish a fresh offline unit baseline. Finish the helper tests before adding workflow tests.
2. Check `human_doc/` for the case's expected project behavior. Ask the user to resolve gaps or conflicts before writing assertions. Before creating a monthly integration or acceptance case, explain what it checks and give a concrete example with representative input and expected outcome. Identify the entry point, each mocked API or client call and its response, the scratch files read or written, and the pass conditions. Wait for approval before creating the case. [TEST-GEN-901](#test-gen-901)
3. Run cases in the requested scope in a fresh R process. Record the exact command, outcome, call counts, condition messages, and file or log changes. Restore scoped bindings, clocks and environment variables. For an inconsistency or open requirement, explain the evidence, the expected and observed behavior where known, and what each choice would change. Give a concrete example and label hypothetical data before asking the user to decide. [TEST-GEN-901](#test-gen-901)
4. After the focused runs, evaluate the cases against the plausible defects below. Use disposable source copies for mutations. Run the ordinary offline suite and relevant package checks within the authorized scope. Record runtime and dependency versions, skipped checks, and remaining work. [TEST-GEN-901](#test-gen-901) · [VER-MQL-304](../verification/README.md#ver-mql-304)

**Monthly workflow dependencies.**

For a monthly cycle, update the hosted template, then create the new survey from its QSF, then send the new survey to the analyst. Wait for a response after sending, then retrieve the latest available response and question descriptions. Use the saved retrieval outputs to generate and send the report. Each operation has its own entry point. The workflow hands off through `UpdateMonthlyTemplate`, `CreateSurvey`, `SendSurvey`, `RetrieveResponse` and `RetrieveQuestionDesc`, and finally `SendReport`. Response availability is a separate condition after the send marker. Automatic retrieval ends at the deadline, so later submissions do not change the saved data unless someone intervenes manually. [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-MQL-404](../requirements/README.md#req-mql-404)

For positive cases, use the selected month's prerequisite markers in the scratch logs. Review cases for missing or stale prerequisites before running them. TEST-MQL-223 needs at least one successful monthly template update in the target calendar month. TEST-MQL-224 needs the creation marker. TEST-MQL-226 needs the send marker and a response. TEST-MQL-228, TEST-MQL-230 and TEST-MQL-231 need the saved retrieval pointers and files. TEST-MQL-291 checks that a zero-row export with the expected columns and question map cannot replace saved data or record retrieval. [BUG-MQL-207](../known_bugs_and_findings/README.md#bug-mql-207) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208)

**Common setup.**

Use the template naming guide to check synthetic question tags, exported headers, and monitor and follow-up row labels against the package's conventions. [DOC-MQL-001](../documentation/README.md#doc-mql-001)

- Copy the current tracked package and fixtures to a disposable source tree and start `Rscript --vanilla` using the [TEST-GEN-903](#test-gen-903). Give each case a fresh temporary upload root B, a decoy upload root A as `UPLOAD_ROOT_FOLDER`, and a separate scratch `RECORDS_ROOT_FOLDER` where applicable. Use scratch working, home, cache and temporary paths for any client or tool that could create files there. Scope all environment changes with `withr`. Use dummy tokens and `example.test` addresses.
- Freeze `Sys.Date()` to `2026-05-18` and, for schedule assertions, `Sys.time()` to `2026-05-18 12:00:00 UTC`. Use the local clock mock seen in the date regressions. May has key `2026-05-01`. A historical call with `current_date = as.Date("2026-04-18")` has key `2026-04-01`. Use distinct May/April rows and IDs to expose date and root mixups. [Date regressions](../../tests/testthat/test-Workflow_Dates.R)
- Use real XLSX and CSV operations inside the scratch roots. Write synthetic workbooks with `openxlsx`, including canonical row-2 headings and any required `SitesAndHosts` rows. Give each fixture descriptive, distinct device and site IDs. Seed a header-only CSV where a workflow opens an existing log. Use the package's CSV schemas as a reference for the header and type choices. Capture the initial inventory and file hashes where the oracle is preservation. [REQ-MQL-001](../requirements/README.md#req-mql-001) · [CSV schemas](../../inst/extdata/CSV)
- For direct Qualtrics and SMTP2GO calls, install a scoped `httptest2` request interceptor that captures the method, destination, dummy authentication header and serialized body before replaying a hand-authored HTTP response. Reject every request outside the case's explicit list locally. Keep request builders and response parsing real. For retrieval, set synthetic session credentials, stub `qualtRics::fetch_survey()`, reject calls to `qualtRics::qualtrics_api_credentials()`, and use the real `extract_colmap()` on a synthetic `column_map` attribute. [qualtRics column-map contract](https://docs.ropensci.org/qualtRics/reference/extract_colmap.html) · [REQ-MQL-406](../requirements/README.md#req-mql-406)
- For ordinary report cases, stub `render_report_template()` to capture the template path, parameters, and requested output path and write predetermined bytes to a scratch `.pdf` path. Compare the SMTP attachment with those bytes. Real PDF formatting belongs to `TEST-MQL-234`. Confirm that expected mock calls occurred, and inspect zero-call guards on skipped or failed paths.

**Black-box and White-box criteria.**

- **Black-box.** Design the case from documented requirements and interface contracts before reading the relevant implementation. Record the expected behavior and the evidence that establishes it.
- **White-box.** Use this label whenever implementation review informs the case inputs, setup, or assertions. Derive expected behavior independently from the requirements and interface contracts.

Source review informed the unit and integration designs. The acceptance cases use the standalone SOP and public interfaces to define what the analyst can observe. Use the documented inputs and provider interfaces when preparing those cases. If source review informs a new choice of inputs, setup or assertions, apply the White-box criterion to that test. Confirm expected behavior with the user when the requirements leave a material question open. [TEST-GEN-901](#test-gen-901)

**Current scope.** The one-analyst scope is confirmed. The next-survey tracker rules allow prior resolved entries in the log and require only open entries in follow-up questions. Unanswered statuses, repeated flags, tied response timestamps, partial remote writes, concurrency, and live handling before an analyst has responded still need evidence or decisions. Manual intervention can load late responses after automatic retrieval ends. The user's ordinary live run supports monthly workflow compatibility in their setup. Keep the request assertions and no-response regressions in the offline suite. [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [REQ-MQL-404](../requirements/README.md#req-mql-404) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208) · [VER-MQL-304](../verification/README.md#ver-mql-304) · [VER-MQL-336](../verification/README.md#ver-mql-336)

**Mutation targets.** Check that an isolated source change dropping a prior issue is detected by [TEST-MQL-230](#test-mql-230), disregarding the selected host by [TEST-MQL-224](#test-mql-224), retaining the oldest response by [TEST-MQL-226](#test-mql-226), and logging before SMTP acceptance by [TEST-MQL-232](#test-mql-232). Restore the original files after each exercise.

### TEST-MQL-015

**Qualtrics API helpers.**

Cover request helpers in `Qualtrics_Helper_Main.R` with a table of hand-authored URL paths, HTTP methods, selected hosts and expected request bodies by action. Include survey/QSF, question, flow, contact and distribution operations. For distribution, pin the clock on an ordinary day and check the subject month, delayed send time and individual/multiple setting using literal expected strings. The expiry regression captures JSON for January 31 in a leap and a non-leap year and for an instant whose local and UTC months differ. Exercise documented errors and check that a failed request stays a failure at the helper boundary. This detects routing to the default host despite an explicit choice, misplacing the survey ID, or dropping question fields. [BUG-MQL-008](../known_bugs_and_findings/README.md#bug-mql-008) · [VER-WQL-312](../verification/README.md#ver-wql-312) · [Distribution help](../../man/distribute_qualtrics_survey.Rd)

Unit plan. Previous label `UT-015`. Requirements [REQ-MQL-008](../requirements/README.md#req-mql-008) · [REQ-GEN-017](../requirements/README.md#req-gen-017) · [REQ-MQL-312](../requirements/README.md#req-mql-312) · [REQ-WQL-322](../requirements/README.md#req-wql-322). Related records [BUG-MQL-110](../known_bugs_and_findings/README.md#bug-mql-110). Relevant test code [test-Qualtrics_Helper_Main.R](../../tests/testthat/test-Qualtrics_Helper_Main.R).

### TEST-MQL-016

**Qualtrics logic and question shapes.**

Test the logic, flow and matrix constructors with literal nested lists. One example has an `EmbeddedField` equality on `RecipientEmail` with `NA` mapped to `"0"`. Two rows with different devices and recipients distinguish ordering and association. Use fixed answer and display logic objects when `changeAnswer = FALSE` to demonstrate exact preservation. For unsupported vector lengths or empty choices, use a documented contract or record the gap. This detects a condition with the wrong address, inverted branch logic or overwritten answers. [Logic help](../../man/create_display_logic_qualtrics.Rd) · [Row and logic help](../../man/generate_ID_and_email_logics_lists_qualtrics.Rd)

Unit plan. Previous label `UT-016`. Requirements [REQ-MQL-312](../requirements/README.md#req-mql-312). Relevant test code [test-Qualtrics_Helper_LogicAndFlow.R](../../tests/testthat/test-Qualtrics_Helper_LogicAndFlow.R).

### TEST-MQL-017

**Qualtrics log and response helpers.**

Use two periods, two roots and literal rows through log readers/writers, `monitor_snapshot_path()`, `get_qualtrics_report_files()` and the response/recipient helpers. Prove that the first `CreateSurvey` ID and the latest response and question-file pointers serve their distinct contracts. Cover a missing prior-period input, a recorded `SendReport` and private or unmatched metadata. For `concentrate_unresolved_monitor_qualtrics()`, retain all pre-existing rows with an empty category and append one documented asterisk-derived issue without losing prior rows. This detects data loss, wrong dated file choices and treating an unrelated send as completion. [BUG-MQL-002](../known_bugs_and_findings/README.md#bug-mql-002) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

Unit plan. Previous label `UT-017`. Requirements [REQ-MQL-313](../requirements/README.md#req-mql-313) · [REQ-MQL-002](../requirements/README.md#req-mql-002) · [REQ-GEN-104](../requirements/README.md#req-gen-104) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Relevant test code [test-Qualtrics_Helper_Secondary.R](../../tests/testthat/test-Qualtrics_Helper_Secondary.R).

### TEST-MQL-018

**Monthly snapshot and unresolved question helpers.**

Test `copy_original_QAMonitorFile()` with known scratch bytes, date `2026-04-18`, and literal target `CAMNMonitorTracking_2026-04-01.xlsx`. Check source bytes, existing destination replacement and missing-source failure. For `update_list_unresolved_monitor_qualtrics()`, fake an existing question and use an exact scratch list with one open and one resolved row. Assert only the open row reaches the matrix update and existing answers survive. This detects stale snapshot names and inappropriate question contents. [Snapshot help](../../man/copy_original_QAMonitorFile.Rd) · [Unresolved question help](../../man/update_list_unresolved_monitor_qualtrics.Rd)

Unit plan. Previous label `UT-018`. Requirements [REQ-MQL-315](../requirements/README.md#req-mql-315) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Source [test-Download_HelperClarity.R](../../tests/testthat/test-Download_HelperClarity.R) · [test-Clarity_HistoricalReport.R](../../tests/testthat/test-Clarity_HistoricalReport.R).

### TEST-MQL-111

**Report submission to send log.**

Extend weekly and monthly `SendReport` coverage using real report selection and log operations. Use scoped scratch rendering and replay the SMTP response at the HTTP request boundary. Exercise PDF-only, HTTP 200 with provider-reported failure, missing acceptance, confirmed submission, and rerun after confirmation. Assert a render error stops before submission and logging. Only the confirmed submission adds one `SendReport` for the selected period. Subsequent attempts skip submission. Assert the outgoing recipient array and expected attachment at the request boundary. This detects treating an HTTP success as acceptance, logging before rendering or submission, or sending twice. [BUG-GEN-019](../known_bugs_and_findings/README.md#bug-gen-019) · [BUG-GEN-020](../known_bugs_and_findings/README.md#bug-gen-020)

Integration plan. Previous label `IT-011`. Requirements [REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-119](../requirements/README.md#req-gen-119) · [REQ-GEN-020](../requirements/README.md#req-gen-020). Relevant test code [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R).

### TEST-MQL-201

**Import and rename a Qualtrics QSF.**

Replay a QSF result and verify the rename preserves its other fields. Inspect the multipart name, file type and serialized QSF. Check the imported ID, handling of an absent ID, and temporary-file cleanup on success and HTTP rejection. Check the ID targeted by activation and publication. [QSF import helper](../../man/create_survey_qsf.Rd) · [VER-MQL-301](../verification/README.md#ver-mql-301)

Defects exposed include Original name retained, template fields lost, incompatible multipart request, wrong survey ID used, temporary file leaked.

White-box unit group. Previous label `MQ-U01`. Requirements [REQ-MQL-202](../requirements/README.md#req-mql-202). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_Helper_Main.R](../../tests/testthat/test-Qualtrics_Helper_Main.R). Recorded status. Passed White-box unit.

### TEST-MQL-202

**Build Qualtrics requests for the selected host.**

With a scoped HTTP capture, feed literal directory, list, survey, and message IDs to the request helpers. Check host, paths, and IDs for default and selected datacenters. Check the monthly `Multiple` request option with the clock fixed mid-month. [REQ-MQL-008](../requirements/README.md#req-mql-008) · [Distribution help](../../man/distribute_qualtrics_survey.Rd)

Defects exposed include Correct list created at the wrong host or distributed with a different survey ID.

White-box unit group. Previous label `MQ-U02`. Requirements [REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-MQL-210](../requirements/README.md#req-mql-210) · [REQ-MQL-008](../requirements/README.md#req-mql-008). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_Helper_Main.R](../../tests/testthat/test-Qualtrics_Helper_Main.R). Recorded status. Passed White-box unit.

### TEST-MQL-203

**Configure matrix and recipient logic.**

Supply a literal question with distinct existing answers, answer order, text and top-level `DisplayLogic`. For `changeAnswer = FALSE`, assert those fields survive and exactly two specified device choices replace the stale rows. For the email-logic helper, assert the literal `RecipientEmail` equality and the documented `NA` sentinel. [Matrix helper](../../man/custom_configure_matrix_question_qualtrics.Rd) · [Email logic](../../man/create_email_logic_qualtrics.Rd)

Defects exposed include Replaced answers or text, swapped devices, inverted recipient logic.

White-box unit group. Previous label `MQ-U03`. Requirements [REQ-MQL-201](../requirements/README.md#req-mql-201) · [REQ-MQL-312](../requirements/README.md#req-mql-312). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_Helper_LogicAndFlow.R](../../tests/testthat/test-Qualtrics_Helper_LogicAndFlow.R). Recorded status. Passed White-box unit.

### TEST-MQL-204

**Resolve dated survey logs and saved responses.**

Seed real May and April log rows and filenames with deliberately different values. Check first matching `CreateSurvey`, last matching response and question-description pointers, missing required historical files, and that a May `SendReport` prevents May file selection even when its saved input is absent. [Log lookup](../../man/get_first_save_data_from_monthly_log.Rd) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

Defects exposed include First/last confusion, cross-month lookup or reopening completed reports.

White-box unit group. Previous label `MQ-U04`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-313](../requirements/README.md#req-mql-313) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_Helper_Secondary.R](../../tests/testthat/test-Qualtrics_Helper_Secondary.R). Recorded status. Passed White-box unit.

### TEST-MQL-205

**Map workbook rows and analyst responses.**

Use one April workbook with canonical row-2 headings and a public device at row 101. Include a private decoy and use the same one-analyst roster for two fixtures, one with a submission and one without. Verify device/site identity, selected month, analyst membership, and the four input fields from one unresolved question-description row. [REQ-GEN-220](../requirements/README.md#req-gen-220) · [Monthly question descriptions](../../man/get_monthly_question_descriptions.Rd)

Defects exposed include Dropped tail row, leaked private monitor, misclassified analyst or mismatched issue key.

White-box unit group. Previous label `MQ-U05`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-001](../requirements/README.md#req-mql-001) · [REQ-GEN-220](../requirements/README.md#req-gen-220). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_Helper_Secondary.R](../../tests/testthat/test-Qualtrics_Helper_Secondary.R). Recorded status. Passed White-box unit.

### TEST-MQL-206

**Carry unresolved issues forward.**

Reuse BUG-MQL-002 regressions with empty categories and literal asterisk flags. Add a focused case if needed with a prior row, one `Cable loose` answer and one `Cable loose (*)` answer. Only the starred answer adds a new `HealthFail` row; the prior row survives. [REQ-MQL-002](../requirements/README.md#req-mql-002) · [REQ-GEN-220](../requirements/README.md#req-gen-220) · [REQ-MQL-208](../requirements/README.md#req-mql-208)

Defects exposed include Empty category erases accumulated rows or unstarred text creates a flag.

White-box unit group. Previous label `MQ-U06`. Requirements [REQ-MQL-208](../requirements/README.md#req-mql-208) · [REQ-MQL-002](../requirements/README.md#req-mql-002) · [REQ-GEN-220](../requirements/README.md#req-gen-220). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_UnresolvedMonitor.R](../../tests/testthat/test-Qualtrics_UnresolvedMonitor.R). Recorded status. Passed White-box unit.

### TEST-MQL-207

**Copy a dated snapshot and show open issues.**

Copy known scratch workbook bytes at `2026-05-18` to `CAMNMonitorTracking_2026-05-01.xlsx`; verify overwrite, unchanged source and a clear error for an absent source. For the unresolved question helper, stub only the GET/PUT question boundary and give the real CSV reader one open and one resolved issue. Expect the open issue and preserved answers in the outgoing payload. [Snapshot help](../../man/copy_original_QAMonitorFile.Rd) · [Unresolved question help](../../man/update_list_unresolved_monitor_qualtrics.Rd)

Defects exposed include Wrong suffix or root, overwritten source, resolved issue shown on the survey.

White-box unit group. Previous label `MQ-U07`. Requirements [REQ-MQL-201](../requirements/README.md#req-mql-201) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [REQ-MQL-210](../requirements/README.md#req-mql-210) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Qualtrics_Monthly_UpdateTemplateSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_UpdateTemplateSurvey.R). Recorded status. Passed White-box unit.

### TEST-MQL-208

**Accept SMTP2GO results only after confirmed processing.**

Re-run the SMTP2GO unit cases for one and multiple recipients, positive failed count, failure details and missing acceptance. Add a focused helper case only for a missed requirement. [BUG-GEN-019](../known_bugs_and_findings/README.md#bug-gen-019) · [REQ-GEN-020](../requirements/README.md#req-gen-020)

Defects exposed include Scalar or nested recipient array, HTTP 200 treated as sufficient.

White-box unit group. Previous label `MQ-U08`. Requirements [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-119](../requirements/README.md#req-gen-119) · [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-MQL-301](../verification/README.md#ver-mql-301). Relevant test code [test-Helper_Email.R](../../tests/testthat/test-Helper_Email.R). Recorded status. Passed White-box unit.

### TEST-MQL-221

**Update the template and snapshot.**

- **API mock.** Stub `httr2::req_perform()` for the three question GET/PUT pairs for synthetic survey `SV_MQTemplate2026` and `QID1`, `QID66`, `QID67` at `/API/v3/survey-definitions/{survey}/questions/{question}`. Require the dummy `X-API-TOKEN`. The GETs return distinct matrix definitions in `result` plus request metadata. Capture the real outgoing PUT JSON and return HTTP 200 with a metadata-only body. The earlier replay simulated proxying for the original IAD writes. The corrected default is USF for all six requests. [Get Question](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/get-question/) · [Update Question](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/update-question/) · [BUG-MQL-203](../known_bugs_and_findings/README.md#bug-mql-203)
- **File access.** Create `records/CAMNMonitorTracking.xlsx` with `MonitorStatus` and `SitesAndHosts`, then copy it for real into B's `CSV/QATimeshift/CAMNMonitorTracking_2026-05-01.xlsx` and read both sheets from that snapshot. Read B's `CSV/Imports/MonthlyUpdateQuestion.csv` and `UnresolvedMonitor.csv` and write its `CSV/Exports/QualtricsUpdateLog.csv`. Seed a decoy shortlist, snapshot and log in A.
- **Expected.** The dated copy matches the source bytes. QID1 shows B's selected device from the copied workbook, and QID66/QID67 show only `No` issues. Preserve matrix answers and question-level logic. One `UpdateMonthlyTemplate` row dated `2026-05-18` follows the three successful writes. Compare A's files and the source workbook with their original bytes. This catches a wrong root, a lost matrix answer, or a resolved item appearing in the survey. [Update help](../../man/qualtrics_update_monthly_template_survey.Rd) · [TEST-MQL-591](../../tests/testthat/test-Qualtrics_WorkflowFiles.R)

White-box integration. Previous label `MQ-I01`. Requirements [REQ-MQL-201](../requirements/README.md#req-mql-201) · [REQ-MQL-210](../requirements/README.md#req-mql-210) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-311](../verification/README.md#ver-mql-311). Relevant test code [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Recorded status. Passed White-box integration.

### TEST-MQL-222

**Question update fails partway.**

- **API mock.** Use `httr2::local_mocked_responses()` to replay a successful QID1 GET/PUT and QID66 GET. Return an HTTP 503 response for QID66's PUT with Qualtrics-style `meta.httpStatus`, `meta.requestId` and `meta.error` fields. Keep `req_perform()`'s HTTP error handling real. Reject unexpected requests locally. [Qualtrics response guide](https://developer-docs.qualtrics.com/docs/public-api/instructions/responses/) · [httr2 response mocks](https://httr2.r-lib.org/reference/with_mocked_responses.html)
- **File access.** Recreate the TEST-MQL-221 workbook, shortlist, unresolved list and logs in a fresh scratch tree. Allow the real snapshot copy and inspect its bytes plus the before/after hashes of the logs and imports.
- **Expected.** Observe an `httr2_http_503` error at QID66 after QID1's successful update. The completed snapshot copy remains, and the logs and imports match their initial bytes. The request sequence ends at QID66's PUT. This catches logging success or continuing after a failed question update. [Update workflow](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R#L209) · [VER-MQL-312](../verification/README.md#ver-mql-312)

White-box integration. Previous label `MQ-I02`. Requirements [REQ-MQL-201](../requirements/README.md#req-mql-201) · [REQ-MQL-210](../requirements/README.md#req-mql-210). Related records [VER-MQL-312](../verification/README.md#ver-mql-312). Relevant test code [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Recorded status. Passed White-box integration.

### TEST-MQL-223

**Create, activate and publish the monthly survey.**

- **Status.** Passed offline with 15 assertions after the switch to multipart Import Survey. The user subsequently confirmed ordinary live monthly API operation. The integration rerun after the gate and publication changes remains separately tracked. [VER-MQL-313](../verification/README.md#ver-mql-313) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [VER-MQL-304](../verification/README.md#ver-mql-304)
- **Intended workflow.** Download the current hosted template as QSF and import that definition as a new survey for the month. The separate template updater can change questions on the hosted survey. During creation the source survey is read-only. The fresh survey ID lets each month's responses accumulate separately. [REQ-MQL-202](../requirements/README.md#req-mql-202)
- **API mock for the file-upload case.** Supply the current hosted QSF with a distinctive question and setting through the documented export route. Inspect the monthly `name` and the QSF `file` part with type `application/vnd.qualtrics.survey.qsf` in the multipart `POST /API/v3/surveys`. Check that the downloaded definition is preserved in the upload and return the new survey ID in `result.id`. Replay activation and publication for the new ID. Limit calls to the export, import, activation and publication. [Get Survey](https://www.postman.com/qualtrics-public-apis/qualtrics-public-workspace/http-request/20176414-ce74866c-0ec2-4e65-a3d7-c1b57a8784f0) · [Import Survey](https://developer-docs.qualtrics.com/docs/public-api/surveys/import-survey/) · [Create Survey Version](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/create-survey-version/)
- **File access.** Use a temporary `.qsf` for the exported definition and real scratch exports logs. Seed a successful May `UpdateMonthlyTemplate` in B's `QualtricsUpdateLog.csv`, an April `CreateSurvey` in B's `QualtricsMonthlyLog.csv`, and a May `CreateSurvey` in decoy root A. Supply the hosted template's current definition through the API mock.
- **Expected.** The May update marker satisfies the prerequisite for a new import. The new survey is named for `2026-05-01` and carries the questions and settings from the downloaded template. The only call targeting the template ID is the export. Activation and publication target the imported survey ID. B records one May `CreateSurvey` for that ID. The update and decoy logs retain their original bytes. A same-month repeat leaves the monthly log and request counts intact. TEST-MQL-286 separately checks missing, stale, single and multiple markers. [Create workflow](../../man/qualtrics_create_monthly_survey.Rd) · [BUG-MQL-207](../known_bugs_and_findings/README.md#bug-mql-207)

White-box integration. Previous label `MQ-I03`. Requirements [REQ-MQL-202](../requirements/README.md#req-mql-202) · [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-313](../verification/README.md#ver-mql-313). Relevant test code [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R).

### TEST-MQL-224

**Distribute the logged survey to the analyst.**

- **Status.** Passed offline with 14 assertions. The user confirmed a Multiple link for repeat submissions and that `SendSurvey` marks submission of the distribution request. [REQ-MQL-203](../requirements/README.md#req-mql-203) · [VER-MQL-314](../verification/README.md#ver-mql-314)
- **API mock.** Intercept requests to `https://ca1.qualtrics.com`. Return HTTP 200 with synthetic IDs in `result.id` for the directory mailing-list POST, the contact POST under that list, and `POST /API/v3/distributions`. Bypass the 30-second contact propagation wait. Reject unexpected calls locally. The distribution response represents API acceptance. The user's live monthly result supports whole-list distribution for their setup. [VER-MQL-314](../verification/README.md#ver-mql-314) · [VER-MQL-336](../verification/README.md#ver-mql-336)
- **File access.** Read scratch root B's `CSV/Exports/QualtricsMonthlyLog.csv` with distinct April and May `CreateSurvey` IDs and its `CSV/Imports/MainPersonnel.csv` with one analyst and one maintainer. Give decoy root A different IDs and addresses. Exercise the real log writer in B and compare the hashes of both rosters and the decoy monthly log.
- **Expected.** Use the selected host for all requests and add only the analyst from B. The distribution uses the new list, the test library and message IDs, the May survey ID, and `surveyLink.type = Multiple`. The log has its original contents when the distribution is submitted, then records one May `SendSurvey`. A same-month repeat makes no additional calls or writes. [REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-GEN-104](../requirements/README.md#req-gen-104) · [BUG-MQL-008](../known_bugs_and_findings/README.md#bug-mql-008)

White-box integration. Previous label `MQ-I04`. Requirements [REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-MQL-008](../requirements/README.md#req-mql-008) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-314](../verification/README.md#ver-mql-314). Relevant test code [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R).

### TEST-MQL-225

**Distribution is rejected.**

- **Status.** Passed offline with six assertions. The user confirmed that HTTP 500 leaves `SendSurvey` absent so a later run can retry. [REQ-MQL-203](../requirements/README.md#req-mql-203) · [VER-MQL-315](../verification/README.md#ver-mql-315)
- **API mock.** Use the alternate host from TEST-MQL-224. Accept the mailing-list and contact POSTs and bypass the propagation delay. Return HTTP 500 with `meta.httpStatus`, `meta.requestId` and `meta.error` on `POST /API/v3/distributions`. Capture the attempted delivery request and fail locally on unexpected calls. [Qualtrics responses](https://developer-docs.qualtrics.com/docs/public-api/instructions/responses/) · [VER-MQL-315](../verification/README.md#ver-mql-315)
- **File access.** Use a scratch selected root with one May creation and one analyst. Compare the real scratch roster and monthly log hashes before and after the failed distribution.
- **Expected.** The workflow submits a distribution for the expected mailing list and May survey, then surfaces `httr2_http_500`. The request sequence stops there. Both scratch CSVs keep their initial bytes and the log has no `SendSurvey` marker. The missing marker leaves a later run eligible. [Monthly send help](../../man/qualtrics_send_monthly_survey.Rd)

White-box integration. Previous label `MQ-I05`. Requirements [REQ-MQL-203](../requirements/README.md#req-mql-203). Related records [VER-MQL-315](../verification/README.md#ver-mql-315). Relevant test code [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R).

### TEST-MQL-226

**Retrieve and save the latest response per analyst.**

- **Status.** Passed offline with nine assertions. The user confirmed that `RecipientEmail` is the analyst field in the monthly export. [REQ-MQL-404](../requirements/README.md#req-mql-404) · [VER-MQL-316](../verification/README.md#ver-mql-316)
- **API mock.** Set synthetic session credentials and reject calls to `qualtRics::qualtrics_api_credentials()`. `fetch_survey()` returns three unsorted synthetic records for the same `RecipientEmail` with a real `column_map` attribute. Use `RecordedDate` values of `10:00`, `11:00`, and `09:00` UTC with distinct answers. Keep the real `extract_colmap()`. [VER-MQL-316](../verification/README.md#ver-mql-316) · [VER-MQL-337](../verification/README.md#ver-mql-337)
- **File access.** Seed April and May `CreateSurvey` and `SendSurvey` rows in scratch root B. Give decoy root A a different April survey and existing response and question-description files. Write `CSV/Qualtrics/Monthly/Qualtrics_Monthly_Response_monthOf_2026-04-01.csv` and `QuestionDescription_monthOf_2026-04-01.csv` under B and append both log pointers.
- **Expected.** Fetch the April survey logged in B. The response CSV has only the analyst's `11:00` row. The question-description CSV matches the column map and both April log entries point to the written files. All decoy files keep their original bytes. [Monthly retrieval help](../../man/qualtrics_retrieve_monthly_response.Rd) · [TEST-WQL-110](#test-wql-110)

White-box integration. Previous label `MQ-I06`. Requirements [REQ-MQL-404](../requirements/README.md#req-mql-404) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-316](../verification/README.md#ver-mql-316). Relevant test code [test-Workflow_QualtricsMonthlyResponses.R](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R).

### TEST-MQL-227

**Retrieve fails before exports.**

- **Status.** Passed offline with six assertions. The user confirmed that a failed or unusable export must raise an error and leave no new retrieval entries. [REQ-MQL-404](../requirements/README.md#req-mql-404) · [VER-MQL-317](../verification/README.md#ver-mql-317)
- **API mock.** Set synthetic session credentials as in TEST-MQL-226. Make `fetch_survey()` raise the missing-progress-ID error for the logged April survey. Keep network calls outside the replay and verify that the client boundary was reached. [VER-MQL-317](../verification/README.md#ver-mql-317)
- **File access.** Seed the April `CreateSurvey` and `SendSurvey` rows, the existing `RetrieveResponse` and `RetrieveQuestionDesc` pointers, and the two saved April CSVs in a scratch root. Compare the original bytes of all three files after the failed fetch.
- **Expected.** The previous response CSV says the monitor was `Offline`. A failed replacement fetch surfaces the client error and leaves both saved CSVs and their April pointers intact. No additional files or log entries appear. TEST-MQL-291 covers a zero-row result returned as data. [Monthly retrieval help](../../man/qualtrics_retrieve_monthly_response.Rd) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208)

White-box integration. Previous label `MQ-I07`. Requirements [REQ-MQL-404](../requirements/README.md#req-mql-404). Related records [VER-MQL-317](../verification/README.md#ver-mql-317). Relevant test code [test-Workflow_QualtricsMonthlyResponses.R](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R).

### TEST-MQL-228

**Retrieve into a historical report.**

- **Status.** Passed offline with 11 assertions. The question-description parser emitted three warnings on the mixed column map. [VER-MQL-318](../verification/README.md#ver-mql-318) · [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211)
- **Example.** In May, regenerate the April report. The April snapshot lists monitor `555901`. The April analyst response marks it `Online` and answers `Yes` on the March issue with the note `Reconnected at site`. Use different monitor IDs in the May and decoy snapshots.
- **API and renderer mocks.** Set synthetic session credentials and return the one April submission and its question map from `fetch_survey()`. Keep the real column-map extractor. Stub rendering to capture the assembled report data and write a placeholder at the requested path. Make an SMTP2GO call fail the case locally.
- **File access.** Run `qualtrics_retrieve_monthly_response()` in scratch root B, then pass its new April CSVs and log pointers to `qualtrics_generate_monthly_report(send_email = FALSE)`. Seed an older April response pointer, April and May workbooks, the analyst roster, the question tags, and the active issue tracker. Keep a decoy month snapshot under root A to detect use of the default root.
- **Expected.** The report data uses the latest April export and April snapshot. It shows the analyst as submitted and joins the resolution and note to the March issue. The renderer receives `DataQAReport - 2026-04-01.pdf`, the active tracker and decoy files keep their bytes, and the log gains no `SendReport` entry. The case checks the data passed to the renderer. TEST-MQL-234 covers the rendered PDF. [REQ-GEN-120](../requirements/README.md#req-gen-120)

White-box integration. Previous label `MQ-I08`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-404](../requirements/README.md#req-mql-404) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-318](../verification/README.md#ver-mql-318). Relevant test code [test-Workflow_QualtricsMonthlyResponses.R](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R).

### TEST-MQL-229

**Historical input missing before rendering.**

- **Status.** Passed offline with five assertions. [VER-MQL-319](../verification/README.md#ver-mql-319)
- **API and renderer guards.** Reject Qualtrics credentials and fetch calls, HTTR2 requests, SMTP2GO submission and rendering. Request email to verify that the missing prerequisite also stops that path.
- **File access.** Seed B's April response CSV, both retrieval pointers, April workbook and unresolved list. Leave the logged question-description CSV absent from B and put a valid file of that name in A to expose a fallback. Record both scratch roots' file inventories and hashes.
- **Expected.** Raise an error identifying the missing B file. All guarded call counts are zero, the report directory is absent, and the log, unresolved list and other scratch inputs retain their bytes. This catches a wrong-root fallback or a skipped prerequisite. [REQ-GEN-120](../requirements/README.md#req-gen-120) · [REQ-GEN-104](../requirements/README.md#req-gen-104)

TEST-MQL-229 derives its oracle from the approved historical-input and selected-root requirements. The April log names both exports and only the response exists in the selected root. The question descriptions in the decoy root make cross-root borrowing possible. The case requires an error naming the selected root's missing file and checks zero calls, file inventories, hashes and absence of a report directory. These checks distinguish the expected failure from an unrelated error, silent completion or creation of any report output. [TEST-MQL-229](#test-mql-229) · [VER-MQL-319](../verification/README.md#ver-mql-319)

White-box integration. Previous label `MQ-I09`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-MQL-319](../verification/README.md#ver-mql-319). Relevant test code [test-Workflow_QualtricsMonthlyResponses.R](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R).

### TEST-MQL-230

**Current report carries issues forward.**

- **Status.** Passed offline with eight assertions. The mixed question descriptions reproduced the three BUG-MQL-211 warnings. [VER-MQL-320](../verification/README.md#ver-mql-320) · [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211)
- **API mock.** Stub only rendering to capture the output parameters and write a fixed scratch artifact. Reject Qualtrics and SMTP2GO calls.
- **File access.** Read B's real May log, saved response and question-description CSVs, May XLSX snapshot, roster, shortlist and unresolved list. Run the real report collector and unresolved update. Read back B's written `UnresolvedMonitor.csv`.
- **Expected.** The analyst answers `No` for the April `TrackingFail` on `555901` and gives PurpleAir monitor `555902` the May health answer `Weak Wi-Fi (*)`. The other PurpleAir and Clarity answers are unstarred. The output contains the original April row and one May `HealthFail` for `555902`. The renderer receives `DataQAReport - 2026-05-01.pdf` once, and the monthly log retains its original bytes. This catches a lost issue, a wrong month or a PDF-only run marking email sent. [BUG-MQL-002](../known_bugs_and_findings/README.md#bug-mql-002) · [BUG-GEN-020](../known_bugs_and_findings/README.md#bug-gen-020)

TEST-MQL-230 derives the literal two-row tracker expectation from the approved carry-forward and asterisk rules. The April `TrackingFail` remains open because the analyst answers `No`. The May `Weak Wi-Fi (*)` answer adds one `HealthFail` for the May PurpleAir monitor. Unstarred tracking, archive and Clarity answers leave the set of new issues at one. The renderer captures the previous issue and note to verify that the answer reached the report, and input hashes verify that PDF-only generation preserved the send log and saved files. [TEST-MQL-230](#test-mql-230) · [VER-MQL-320](../verification/README.md#ver-mql-320)

White-box integration. Previous label `MQ-I10`. Requirements [REQ-MQL-207](../requirements/README.md#req-mql-207) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [REQ-MQL-002](../requirements/README.md#req-mql-002) · [REQ-GEN-220](../requirements/README.md#req-gen-220) · [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-MQL-320](../verification/README.md#ver-mql-320). Relevant test code [test-Workflow_QualtricsMonthlyResponses.R](../../tests/testthat/test-Workflow_QualtricsMonthlyResponses.R).

### TEST-MQL-231

**Confirmed email submission and duplicate suppression.**

- **Status.** Passed offline with 20 assertions. The first invocation reproduced the three BUG-MQL-211 warnings. [VER-MQL-321](../verification/README.md#ver-mql-321) · [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211)
- **API mock.** Capture rendering and create known scratch bytes. Intercept SMTP2GO `POST /v3/email/send` with HTTP 200 and `data = {"succeeded": 2, "failed": 0, "failures": []}`. Reject Qualtrics calls and any further render/SMTP request in the duplicate invocation.
- **File access.** Read real April report files and B's current roster with one maintainer, one admin and one analyst. Read the scratch report through the real attachment encoder. Inspect B's real log before submission and after acceptance. Remove the scratch April snapshot after confirmation to test that the repeat returns without requiring it.
- **Expected.** The serialized `to` is a flat array containing `maintainer@example.test` and `admin@example.test`. The attachment is `DataQAReport - 2026-04-01.pdf`, has MIME type `application/pdf`, and decodes to the bytes written by the renderer. One April `SendReport` is written after acceptance. Repetition adds no render calls, requests or rows. This catches a false sent state, bad attachment, wrong recipient selection or repeat submission. [VER-MQL-321](../verification/README.md#ver-mql-321) · [BUG-GEN-020](../known_bugs_and_findings/README.md#bug-gen-020)

TEST-MQL-231 uses the roster roles as the recipient oracle and the SMTP2GO documentation for the serialized request shape. The renderer writes fixed binary bytes. The test decodes the captured attachment through `jsonlite` and compares it with those bytes independently of the production encoder. A hash at the HTTP boundary verifies that `SendReport` is absent at submission. The returned acceptance must add one April entry. Removing the scratch snapshot then checks that repeating the send with a completion marker returns without requiring the workbook, rendering or submitting. [TEST-MQL-231](#test-mql-231) · [VER-MQL-321](../verification/README.md#ver-mql-321) · [VER-MQL-321](../verification/README.md#ver-mql-321)

White-box integration. Previous label `MQ-I11`. Requirements [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-020](../requirements/README.md#req-gen-020) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-MQL-321](../verification/README.md#ver-mql-321). Relevant test code [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R).

### TEST-MQL-232

**HTTP 200 without a successful email.**

- **Status.** Passed offline with 10 assertions. Both attempts reproduced the three BUG-MQL-211 parser warnings. [VER-MQL-322](../verification/README.md#ver-mql-322) · [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211)
- **API and renderer mocks.** The renderer stub writes fixed attachment bytes for each attempt. The first SMTP2GO HTTP 200 reports `succeeded = 1`, `failed = 1`, and a synthetic rejection detail for `admin@example.test`. The retry receives HTTP 200 with `succeeded = 0`, `failed = 0`, and empty `failures`. Reject Qualtrics calls.
- **File access.** Use real B April inputs, roster, attachment reads and monthly log. Hash the original log and active unresolved list, and inspect them after each call.
- **Expected.** Surface the accepted and failed counts and the rejection detail, then the missing-acceptance error. Both attempts reach submission with the expected attachment bytes and preserve the log and active list. This catches treating HTTP 200, partial acceptance or a zero count as a confirmed send. [VER-MQL-322](../verification/README.md#ver-mql-322) · [REQ-GEN-119](../requirements/README.md#req-gen-119)

TEST-MQL-232 applies the processing-failure and positive-acceptance rules to two attempts on the same April files. The first HTTP 200 carries a partial rejection with a positive success count. The second carries zero successes and no failure details. Distinct errors show that each response reached the relevant check. The captured second request verifies that partial rejection left the report eligible. Comparing original file hashes after each attempt detects false send completion or writes to the active tracker during historical reporting. [TEST-MQL-232](#test-mql-232) · [VER-MQL-322](../verification/README.md#ver-mql-322)

White-box integration. Previous label `MQ-I12`. Requirements [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-119](../requirements/README.md#req-gen-119) · [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-MQL-322](../verification/README.md#ver-mql-322). Relevant test code [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R).

### TEST-MQL-233

**Render failure stops email submission.**

- **Status.** Passed offline with six assertions. The data collector reproduced the three BUG-MQL-211 parser warnings before reaching the renderer. [VER-MQL-323](../verification/README.md#ver-mql-323) · [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211)
- **API and renderer guards.** Request email. Capture the requested PDF path and make the stub raise `Synthetic April render failure` before writing. Reject every SMTP2GO, Qualtrics and HTTP call.
- **File access.** Use the real April saved files, snapshot, roster, tracker and monthly log under B. Compare the file inventory and hashes before and after the call.
- **Expected.** The caller receives the synthetic render error. The attempted path is `DataQAReport - 2026-04-01.pdf`. There are no report files or external calls, and the inputs and monthly log retain their original bytes. This catches a send triggered by an incomplete render. [TEST-MQL-111](#test-mql-111)

TEST-MQL-233 uses the required render-before-submit handoff and confirmed-send logging rule. The render stub receives the expected April path and raises a known error before writing a file. A distinct error from any attempted submission would fail the case. Call counts and the scratch file inventory verify that rendering was attempted once and that the error stopped the workflow before email, report output or log changes. File hashes back the preservation assertions. [TEST-MQL-233](#test-mql-233) · [VER-MQL-323](../verification/README.md#ver-mql-323)

White-box integration. Previous label `MQ-I13`. Requirements [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-MQL-323](../verification/README.md#ver-mql-323). Relevant test code [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R).

### TEST-MQL-234

**Render the installed monthly template locally.**

- **Status.** Passed offline with 13 assertions. The initial render failed at a Windows short temporary path. The full spelling of the same path let the PDF and text checks complete. [VER-MQL-324](../verification/README.md#ver-mql-324) · [VER-MQL-324](../verification/README.md#ver-mql-324)
- **API mock.** Reject every Qualtrics and SMTP2GO call. Run the real template resolution, staging and R Markdown/Pandoc/PDF toolchain with egress blocked.
- **File access.** Build and install into a scratch library and run outside the checkout. Use real April CSVs and an XLSX snapshot with one PurpleAir and one Clarity row. Supply the complete synthetic question-tag and answer set used by the bundled template. Capture installed template hashes before and after. Put PDF and intermediate files in scratch locations only.
- **Expected.** The bundled template renders `DataQAReport - 2026-04-01.pdf` with a PDF signature. The extracted text contains `Month of 4 - 2026`, PurpleAir ID `555901` and site code `APPA`, and Clarity ID `CLAPR001` and site code `APCL`. The installed template inventory and hashes, the monthly log, and the active unresolved list retain their original contents. Record R, Pandoc, LaTeX and PDF extractor versions. [REQ-GEN-018](../requirements/README.md#req-gen-018) · [Monthly template](../../inst/report-templates/Qualtrics_Monthly_SurveyReportTemplate.Rmd)

TEST-MQL-234 uses the user's approved installed-template and historical-report rules. The synthetic April workbook and responses carry `555901` at `APPA` and `CLAPR001` at `APCL`. An independent PDF text extractor checks the literal IDs and site codes and the April subtitle after the real renderer runs. The signature check, installed namespace and template paths, and template inventory and hashes verify that the installed template produced a real PDF without editing the installed files. Scratch input hashes verify historical preservation. [TEST-MQL-234](#test-mql-234) · [VER-MQL-324](../verification/README.md#ver-mql-324)

White-box integration. Previous label `MQ-I14`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-GEN-018](../requirements/README.md#req-gen-018) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-MQL-324](../verification/README.md#ver-mql-324).

### TEST-MQL-241

**The monthly invitation identifies the review cycle.**

- **Status.** Passed offline with nine assertions. [VER-MQL-331](../verification/README.md#ver-mql-331)
- **Requirement and oracle.** The SOP pairs a survey invitation naming the current month with review of the previous month's measurements. For a review on May 4, 2026, expect a May 2026 QA invitation whose survey reference is the May survey. April is the measurement month in the scenario. Accept an unambiguous display of May 2026. Use distinct synthetic survey IDs for April and May. The distribution request is the observable handoff for the invitation. [SOP Procedure](../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) · [Monthly send help](../../man/qualtrics_send_monthly_survey.Rd)
- **API mock.** Replay Qualtrics POSTs for directory mailing-list creation, adding the analyst as a contact, and `/API/v3/distributions`. Reply with a synthetic list ID, contact confirmation, and distribution ID. Capture `header.subject` and `surveyLink.surveyId` in the distribution request. Fail locally on unexpected calls. [VER-MQL-331](../verification/README.md#ver-mql-331)
- **File access.** Create scratch `CSV/Imports/MainPersonnel.csv` with one analyst and `CSV/Exports/QualtricsMonthlyLog.csv` with distinct April and May creation entries. Pin the case clock and reference date to May 4. The creation rows are preserved and a single `SendSurvey` dated `2026-05-01` follows mocked acceptance. [REQ-MQL-203](../requirements/README.md#req-mql-203)
- **Defect exposed.** The May invitation names April or sends a link to the April survey.

TEST-MQL-241 uses the SOP's review-calendar rule, public workflow arguments, and the Qualtrics request schema. May 4 corresponds to the May invitation cycle and April measurements. Distinct synthetic IDs in the creation log expose a link to the wrong month's survey. The subject assertion accepts written and numeric May 2026 formats. The log assertion checks preservation of the two original rows and the new May `SendSurvey` date and action after the mocked distribution response. [TEST-MQL-241](#test-mql-241) · [VER-MQL-331](../verification/README.md#ver-mql-331)

Black-box acceptance. Previous label `MQ-B01`. Requirements [REQ-MQL-205](../requirements/README.md#req-mql-205) · [REQ-MQL-203](../requirements/README.md#req-mql-203). Related records [VER-MQL-331](../verification/README.md#ver-mql-331). Relevant test code [test-Workflow_QualtricsMonthlyAcceptance.R](../../tests/testthat/test-Workflow_QualtricsMonthlyAcceptance.R).

### TEST-MQL-242

**The PurpleAir checklist covers each eligible device.**

- **Status.** Passed offline with sixteen assertions. Both workbook variants produced the same two checklist rows and passed the snapshot and update-log checks. [VER-MQL-332](../verification/README.md#ver-mql-332)
- **Requirement and oracle.** The SOP directs analysts to check each PurpleAir II listed at a public network site and identifies devices by their 4-to-6-digit indexes. Give public devices `1234` and `654321` the same public site name. Add private device `34567` at the same site as a second input variant. The public checklist in both variants contains the two eligible indexes exactly once in the selected PurpleAir question. Compare the set so display order is immaterial. [SOP section B](../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx)
- **API mock.** Replay Qualtrics question GETs with synthetic matrix definitions and return HTTP 200 for PUTs to `/API/v3/survey-definitions/{survey}/questions/{question}`. Read the selected checklist's displayed rows from `Choices` and `ChoiceOrder` in the captured PUT. Include synthetic definitions for the two SOP follow-up questions and use the same off-host proxy replay as TEST-MQL-221. [VER-MQL-311](../verification/README.md#ver-mql-311)
- **File access.** Create two scratch versions of `CAMNMonitorTracking.xlsx` and supply a test question shortlist and a header-only `UnresolvedMonitor.csv`. Freeze the date at May 18. Run the public updater for each workbook in its own scratch root. Compare each source workbook with its byte-identical `CAMNMonitorTracking_2026-05-01.xlsx` snapshot. Expect one `UpdateMonthlyTemplate` dated `2026-05-18` in each log after the replayed updates. [Template update help](../../man/qualtrics_update_monthly_template_survey.Rd) · [VER-MQL-311](../verification/README.md#ver-mql-311)
- **Defect exposed.** Device rows collapse by site, a valid 4- or 6-digit index disappears, or a private device appears in the public checklist.

TEST-MQL-242 derives the expected checklist from the SOP's public-device rule and 4-to-6-digit index range. Both public devices use the same site name and short code to expose a grouping error. Adding the private device leaves the two expected public indexes identical across variants. The provider's `ChoiceOrder` and `Choices` fields identify the displayed rows, and comparison of the sorted index vector detects duplicates regardless of display order. The snapshot and log checks use the public updater contract and the recorded TEST-MQL-221 evidence. [TEST-MQL-242](#test-mql-242) · [VER-MQL-332](../verification/README.md#ver-mql-332)

Black-box acceptance. Previous label `MQ-B02`. Requirements [REQ-MQL-206](../requirements/README.md#req-mql-206) · [REQ-MQL-201](../requirements/README.md#req-mql-201). Related records [VER-MQL-332](../verification/README.md#ver-mql-332). Relevant test code [test-Workflow_QualtricsMonthlyAcceptance.R](../../tests/testthat/test-Workflow_QualtricsMonthlyAcceptance.R).

### TEST-MQL-243

**Report data associates a resolved repeat issue with its note.**

- **Status.** Passed offline with nine assertions. All three date, device and reason combinations kept their own resolution and note. The collector reproduced the existing BUG-MQL-211 warnings. [VER-MQL-333](../verification/README.md#ver-mql-333) · [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211)
- **Requirement and oracle.** SOP section D directs the analyst to mark an earlier occurrence of the same monitor problem resolved and add an explanation. For monitor `1234`, seed the same maintenance issue in March and April, plus a distinct April archive issue. The May analyst submission marks March maintenance `Yes` with the note `Repeated in April, follow the April record`. It marks April maintenance and the April archive issue `No` with distinct notes. The public report data must associate each status and note with its own month, device and reason. The analyst supplies the resolutions. [SOP section D](../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) · [Report-data interface](../../man/qualtrics_concentrate_monthly_data_from_responses.Rd)
- **API mock.** Set synthetic session credentials and stub the export call. Supply the single analyst's response with a `column_map` describing all three issues. Keep the real `extract_colmap()` and reject unexpected HTTP requests. [VER-MQL-333](../verification/README.md#ver-mql-333)
- **File access.** Seed the May `CreateSurvey` and `SendSurvey` entries, the tracker, roster, shortlist and dated snapshot in scratch. Real retrieval saves the response and question-description CSVs and appends both May file pointers. The public collector reads those files and preserves the saved inputs and tracker. [VER-MQL-316](../verification/README.md#ver-mql-316)
- **Defect exposed.** The report data joins by device alone, swaps issue notes, or drops the note for a newly resolved issue.

TEST-MQL-243 applies the SOP's requirement to preserve the analyst's disposition and note for each occurrence. Device `1234` is common to all three issues, two issues share a month and two share a reason. The tracker, resolution columns and note columns list the issues in different orders. A literal expected table keyed by month, device and reason exposes missing or swapped values. The May retrieval filename and log checks follow the public contract and recorded TEST-MQL-226 evidence. [TEST-MQL-243](#test-mql-243) · [VER-MQL-333](../verification/README.md#ver-mql-333)

Black-box acceptance. Previous label `MQ-B03`. Requirements [REQ-MQL-207](../requirements/README.md#req-mql-207) · [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-404](../requirements/README.md#req-mql-404). Related records [VER-MQL-333](../verification/README.md#ver-mql-333). Relevant test code [test-Workflow_QualtricsMonthlyAcceptance.R](../../tests/testthat/test-Workflow_QualtricsMonthlyAcceptance.R).

### TEST-MQL-244

**The next survey offers only open issues.**

- **Status.** In the original run, the May PDF rendered and both June follow-up questions offered the April issue. The tracker also retained March with `Resolved = Yes`, which failed the original assertion and is allowed under the clarified rule. The revised full case passed 10 assertions at `ddbcee6`. [VER-MQL-334](../verification/README.md#ver-mql-334) · [VER-GEN-305](../verification/README.md#ver-gen-305) · [BUG-MQL-204](../known_bugs_and_findings/README.md#bug-mql-204)
- **Requirement and oracle.** Seed a resolved January issue, an unanswered February issue, and two other occurrences of the same monitor problem. The analyst marks March `Yes` and April `No`, and flags a May health issue. Two May runs produce identical tracker contents and each June follow-up question lists February, April and May exactly once. The tracker retains all five occurrences. [REQ-MQL-208](../requirements/README.md#req-mql-208) · [VER-GEN-308](../verification/README.md#ver-gen-308)
- **API mock.** Supply both dispositions in a saved synthetic export. Run report generation with email disabled and block external calls during rendering. Limit the June replay to GET and PUT for `QID1`, `QID66` and `QID67` and use the success envelopes already recorded for TEST-MQL-242. [VER-MQL-332](../verification/README.md#ver-mql-332)
- **File access.** Use the May response and question-description CSVs, roster, full shortlist, monthly log, dated tracking snapshot and active `UnresolvedMonitor.csv` in scratch space. Generate the May PDF through the local toolchain verified in TEST-MQL-234. Read the tracker produced by the May run and pass that file to the June updater, which writes the June snapshot and update log. [VER-MQL-324](../verification/README.md#ver-mql-324)
- **Defect exposed.** A resolved issue reappears in the next survey, an open issue is lost, or a retained row carries the wrong disposition.

Black-box acceptance. Previous label `MQ-B04`. Requirements [REQ-MQL-208](../requirements/README.md#req-mql-208) · [REQ-MQL-201](../requirements/README.md#req-mql-201). Related records [VER-MQL-334](../verification/README.md#ver-mql-334). Relevant test code [test-Workflow_QualtricsMonthlyAcceptance.R](../../tests/testthat/test-Workflow_QualtricsMonthlyAcceptance.R).

### TEST-MQL-256

**Reject a second Analyst roster row.**

A monthly roster with a second Analyst stops with a clear error that identifies the offending file.

White-box unit regression. Previous label `MQ-F01-U01`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204). Related records [VER-MQL-201](../verification/README.md#ver-mql-201). Source [test-Qualtrics_Helper_Secondary.R](../../tests/testthat/test-Qualtrics_Helper_Secondary.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-257

**Reject a second analyst in saved monthly responses.**

A saved monthly response export with two distinct analysts stops with a clear error that identifies the offending file.

White-box unit regression. Previous label `MQ-F01-U02`. Requirements [REQ-MQL-204](../requirements/README.md#req-mql-204). Related records [VER-MQL-201](../verification/README.md#ver-mql-201). Source [test-Qualtrics_Helper_Secondary.R](../../tests/testthat/test-Qualtrics_Helper_Secondary.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-261

**Log monthly creation after confirmed publication.**

Fail activation after a synthetic import. Keep the imported ID pending and leave `CreateSurvey` absent. Clear the successful template-update marker in the scratch log. Retry with the saved ID through failed and unconfirmed publication, log completion only after confirmed publication, and suppress a repeated run. [VER-MQL-336](../verification/README.md#ver-mql-336)

White-box unit regression. Previous label `MQ-F02-U01`. Requirements [REQ-MQL-202](../requirements/README.md#req-mql-202) · [REQ-MQL-209](../requirements/README.md#req-mql-209). Related records [VER-MQL-202](../verification/README.md#ver-mql-202). Source [test-Qualtrics_Monthly_CreateSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_CreateSurvey.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-266

**Use one host for Qualtrics question reads and writes.**

Capture request destinations for default and selected datacenters, retaining the survey and question IDs.

White-box unit regression. Previous label `MQ-F03-U01`. Requirements [REQ-MQL-210](../requirements/README.md#req-mql-210). Related records [VER-MQL-203](../verification/README.md#ver-mql-203). Source [test-Qualtrics_Helper_Main.R](../../tests/testthat/test-Qualtrics_Helper_Main.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-267

**Forward the selected host through the matrix helper.**

The shared helper reads and writes its matrix definition at the same selected origin.

White-box unit regression. Previous label `MQ-F03-U02`. Requirements [REQ-MQL-210](../requirements/README.md#req-mql-210). Related records [VER-MQL-203](../verification/README.md#ver-mql-203). Source [test-Qualtrics_Helper_LogicAndFlow.R](../../tests/testthat/test-Qualtrics_Helper_LogicAndFlow.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-268

**Preserve unresolved matrix answers and use one host.**

Use the saved unresolved issue list and verify that both question operations use one host and preserve existing answers.

White-box unit regression. Previous label `MQ-F03-U03`. Requirements [REQ-MQL-201](../requirements/README.md#req-mql-201) · [REQ-MQL-210](../requirements/README.md#req-mql-210). Related records [VER-MQL-203](../verification/README.md#ver-mql-203). Source [test-Qualtrics_Monthly_UpdateTemplateSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_UpdateTemplateSurvey.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-269

**Use the selected host for every monthly question.**

Capture all question read and write requests and check that every one targets the selected origin.

White-box unit regression. Previous label `MQ-F03-U04`. Requirements [REQ-MQL-210](../requirements/README.md#req-mql-210). Related records [VER-MQL-203](../verification/README.md#ver-mql-203). Source [test-Qualtrics_Monthly_UpdateTemplateSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_UpdateTemplateSurvey.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-286

**Require a successful update before new monthly import.**

A missing or wrong-month update marker stops a new import before provider calls. One or more current-month markers permit import. [TEST-MQL-261](#test-mql-261) checks that a pending ID can finish without another update marker.

White-box unit regression. Previous label `MQ-F07-U01`. Requirements [REQ-MQL-202](../requirements/README.md#req-mql-202) · [REQ-MQL-209](../requirements/README.md#req-mql-209). Related records [VER-MQL-207](../verification/README.md#ver-mql-207). Source [test-Qualtrics_Monthly_CreateSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_CreateSurvey.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-291

**Preserve saved monthly files on an empty response export.**

Return a zero-row table with the expected response columns and question map. Expect an error, no column-map extraction, equal hashes for both saved exports, and zero logger calls. A one-row retry calls the extraction stub and writes both CSVs and markers. [VER-MQL-336](../verification/README.md#ver-mql-336)

White-box unit regression. Previous label `MQ-F08-U01`. Requirements [REQ-MQL-404](../requirements/README.md#req-mql-404). Related records [VER-MQL-208](../verification/README.md#ver-mql-208). Source [test-Qualtrics_Monthly_RetrieveSurvey.R](../../tests/testthat/test-Qualtrics_Monthly_RetrieveSurvey.R). Recorded status. Passed offline White-box unit.

### TEST-MQL-521

Qualtrics metadata reader returns exact public valid device/site triples from canonical headings. Detects old `Data sharing setting` lookup, wrong row/association.

Previous label `TC-F01-001`. Requirements [REQ-MQL-001](../requirements/README.md#req-mql-001). Related records [VER-MQL-001](../verification/README.md#ver-mql-001). Source [test-Qualtrics_WorkbookHeaders.R](../../tests/testthat/test-Qualtrics_WorkbookHeaders.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-522

Snapshot monitor reader returns the same hand-written triples. Detects old `Location short code` or `Data sharing setting` lookup.

Previous label `TC-F01-002`. Requirements [REQ-MQL-001](../requirements/README.md#req-mql-001). Related records [VER-MQL-001](../verification/README.md#ver-mql-001). Source [test-Qualtrics_WorkbookHeaders.R](../../tests/testthat/test-Qualtrics_WorkbookHeaders.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-523

Snapshot personnel reader returns exact names, emails, site codes and name parts. Detects old `Host contact person` or `Short code` lookup.

Previous label `TC-F01-003`. Requirements [REQ-MQL-001](../requirements/README.md#req-mql-001). Related records [VER-MQL-001](../verification/README.md#ver-mql-001). Source [test-Qualtrics_WorkbookHeaders.R](../../tests/testthat/test-Qualtrics_WorkbookHeaders.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-541

All categories clear: output identical to the two incoming records. Detects empty category clears carried-forward rows/statuses.

Previous label `TC-F02-001`. Requirements [REQ-MQL-002](../requirements/README.md#req-mql-002). Related records [VER-MQL-002](../verification/README.md#ver-mql-002). Source [test-Qualtrics_UnresolvedMonitor.R](../../tests/testthat/test-Qualtrics_UnresolvedMonitor.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-542

One PA tracking issue and empty incoming table: exactly one hand-specified record survives. Detects later empty category erases the new issue.

Previous label `TC-F02-002`. Requirements [REQ-MQL-002](../requirements/README.md#req-mql-002). Related records [VER-MQL-002](../verification/README.md#ver-mql-002). Source [test-Qualtrics_UnresolvedMonitor.R](../../tests/testthat/test-Qualtrics_UnresolvedMonitor.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-543

Each of the six categories alone: exact incoming two rows plus its one expected new row. Detects gaps before/after append clear earlier records or lose new rows; wrong ID/site/reason association.

Previous label `TC-F02-003`. Requirements [REQ-MQL-002](../requirements/README.md#req-mql-002). Related records [VER-MQL-002](../verification/README.md#ver-mql-002). Source [test-Qualtrics_UnresolvedMonitor.R](../../tests/testthat/test-Qualtrics_UnresolvedMonitor.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-544

All six categories: exact incoming two rows plus six expected rows. Detects replacement instead of append; earlier categories lost.

Previous label `TC-F02-004`. Requirements [REQ-MQL-002](../requirements/README.md#req-mql-002). Related records [VER-MQL-002](../verification/README.md#ver-mql-002). Source [test-Qualtrics_UnresolvedMonitor.R](../../tests/testthat/test-Qualtrics_UnresolvedMonitor.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-545

No observations: incoming table unchanged, including zero-row schema. Detects nULL output or loss of carried-forward rows/schema.

Previous label `TC-F02-005`. Requirements [REQ-MQL-002](../requirements/README.md#req-mql-002). Related records [VER-MQL-002](../verification/README.md#ver-mql-002). Source [test-Qualtrics_UnresolvedMonitor.R](../../tests/testthat/test-Qualtrics_UnresolvedMonitor.R). Recorded status. Regression passed. The original broader run encountered a fixture setup issue later fixed in [BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016). The current unit recheck passed. [VER-MQL-336](../verification/README.md#ver-mql-336)

### TEST-MQL-589

A survey logged in the environment's folder cannot stop creation in the explicit folder. Both sends pick up the survey ID and roster from the explicit folder and log there.

Previous label `TC-F04-009`. Requirements [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-GEN-004](../verification/README.md#ver-gen-004) · [VER-WQL-307](../verification/README.md#ver-wql-307). Source [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Isolated offline replay passed 10 assertions.

### TEST-MQL-591

The monthly updater copies the records workbook into the explicit root, builds its survey matrix from that copy, loads the explicit root's shortlist and unresolved records, and records the update there.

Previous label `TC-F04-011`. Requirements [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Recorded status. Offline regression passed.

### TEST-MQL-661

The distribution helper POSTs to the USF default or the explicitly supplied host

Previous label `TC-F08-001`. Requirements [REQ-MQL-008](../requirements/README.md#req-mql-008). Related records [VER-MQL-008](../verification/README.md#ver-mql-008). Source [test-Qualtrics_DistributionHost.R](../../tests/testthat/test-Qualtrics_DistributionHost.R). Recorded status. Regression passed and hardcoded host mutation detected.

### TEST-MQL-662

The mailing-list helper uses the default or supplied host for both list creation and contact addition

Previous label `TC-F08-002`. Requirements [REQ-MQL-008](../requirements/README.md#req-mql-008). Related records [VER-MQL-008](../verification/README.md#ver-mql-008). Source [test-Qualtrics_DistributionHost.R](../../tests/testthat/test-Qualtrics_DistributionHost.R). Recorded status. Regression passed and both propagation mutations detected.

### TEST-MQL-663

The weekly sender routes all three requests to the default or selected host

Previous label `TC-F08-003`. Requirements [REQ-MQL-008](../requirements/README.md#req-mql-008). Related records [VER-MQL-008](../verification/README.md#ver-mql-008). Source [test-Qualtrics_DistributionHost.R](../../tests/testthat/test-Qualtrics_DistributionHost.R). Recorded status. Mocked workflow passed.

### TEST-MQL-664

The monthly sender routes all three requests to the default or selected host

Previous label `TC-F08-004`. Requirements [REQ-MQL-008](../requirements/README.md#req-mql-008). Related records [VER-MQL-008](../verification/README.md#ver-mql-008). Source [test-Qualtrics_DistributionHost.R](../../tests/testthat/test-Qualtrics_DistributionHost.R). Recorded status. Mocked workflow passed.

### TEST-MQL-901

Both report defaults produce PDFs without attempting email or appending `SendReport`. With email enabled, a confirmed submission appends the action with a filename identical to the rendered PDF and email attachment. [VER-GEN-308](../verification/README.md#ver-gen-308)

Previous label `TC-F20-001`. Requirements [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R). Recorded status. Offline regression passed.

### TEST-MQL-902

Both report workflows raise errors for a rejected submission, a zero success count and a response with no success count. Neither log gains a send entry.

Previous label `TC-F20-002`. Requirements [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-GEN-020](../verification/README.md#ver-gen-020) · [VER-WQL-310](../verification/README.md#ver-wql-310). Source [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R). Isolated offline replay passed 13 assertions.

### TEST-MQL-903

Real data collectors pass the send guard after PDF-only generation and stop once a later email has been accepted and logged.

Previous label `TC-F20-003`. Requirements [REQ-GEN-020](../requirements/README.md#req-gen-020). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Recorded status. Offline workflow passed.

### TEST-MQL-904

April 16, 2026 selects the April 1 monthly period and the Sunday April 12 weekly period. The renderer receives the April workbook and the latest recorded responses from the explicit root. Both send logs use their selected period. Removing the workbook after acceptance cannot trigger another send. The active unresolved CSV remains byte-for-byte identical as text.

Previous label `TC-F20-004`. Requirements [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Workflow_Dates.R](../../tests/testthat/test-Workflow_Dates.R). Recorded status. Offline regression passed.

### TEST-MQL-905

A current period with no responses returns quietly. An earlier period without response entries, a missing recorded description CSV, a missing snapshot, or a future date stops before rendering or emailing.

Previous label `TC-F20-005`. Requirements [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Workflow_Dates.R](../../tests/testthat/test-Workflow_Dates.R). Recorded status. Offline regression passed.

### TEST-MQL-991

**Monthly QA PDF table layout.** White-box unit regression for the report template with prebuilt synthetic report data. Evaluate the template's 16 tables and require page fit, compact padding and thin rules. The Clarity health fixture keeps the literal IDs, tracking codes, signal answers and a starred warning. The follow-up fixture keeps the notes and both resolution colors. The standalone PDF replay measures the right margin, text inset and clearance before dividers. It renders directly from the template with synthetic parameters. [Test code](../../tests/testthat/test-Report_MonthlyQALayout.R) · [PDF replay](../verification/BUG-MQL-213.R) · [REQ-MQL-405](../requirements/README.md#req-mql-405) · [BUG-MQL-213](../known_bugs_and_findings/README.md#bug-mql-213) · [VER-MQL-335](../verification/README.md#ver-mql-335)

### TEST-MQL-992

**Monthly retrieval uses the caller's key and host.** Set synthetic session credentials. Verify that `fetch_survey()` sees the caller's settings and that the session retains them after a client error. Reject credential setup calls, check that the old key argument has been removed, and exercise the missing-session-key guard. White-box unit regression. [Test code](../../tests/testthat/test-Qualtrics_Monthly_RetrieveSurvey.R) · [REQ-MQL-406](../requirements/README.md#req-mql-406) · [VER-MQL-337](../verification/README.md#ver-mql-337)

## weekly_qualtrics

Follow the recorded weekly handoff and apply the caller-owned credentials rule. The shared month-end expiry uses the approved UTC rollover. The zero-row retrieval replay seeds both saved CSVs and log entries and verifies a valid retry. Weekly reporting uses the shared SMTP acceptance rule. [INFO-GEN-002](<../other information/README.md#info-gen-002>) · [VER-WQL-301](../verification/README.md#ver-wql-301) · [REQ-WQL-409](../requirements/README.md#req-wql-409) · [REQ-WQL-322](../requirements/README.md#req-wql-322) · [TEST-WQL-111](#test-wql-111)

### TEST-WQL-110

**Qualtrics retrieval to report inputs.**

Use a selected upload root with a valid sent-survey log, a decoy root and a neighboring period. Mock `qualtRics` at the client boundary and exercise the real response and question-description exports, log writes and report collector. Supply two responses from one recipient at distinct recording times and one from another. Verify that each recipient retains their latest response and that both file pointers name files in the selected root. The weekly log period is `2026-03-29` and the snapshot is from April. A missing saved input stops before rendering.

Configure the synthetic key and host in the test session before calling weekly retrieval. Assert that the fetch observes the caller's configured account, key and host, and that the function leaves the caller's session configuration identical after both success and error. [TEST-WQL-666](#test-wql-666) verifies the credential rule in isolation. The integration replay passed 15 assertions. [VER-WQL-303](../verification/README.md#ver-wql-303) · [Weekly retrieval help](../../man/qualtrics_retrieve_weekly_response.Rd) · [BUG-WQL-105](../known_bugs_and_findings/README.md#bug-wql-105)

Offline integration regression. Previous label `IT-010`. Requirements [REQ-WQL-409](../requirements/README.md#req-wql-409) · [REQ-GEN-104](../requirements/README.md#req-gen-104) · [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [TEST-WQL-111](#test-wql-111) · [TEST-MQL-226](#test-mql-226) · [TEST-MQL-228](#test-mql-228). Relevant test code [test-Workflow_QualtricsWeeklyResponses.R](../../tests/testthat/test-Workflow_QualtricsWeeklyResponses.R).

### TEST-WQL-111

**Weekly empty-response export preserves saved data.**

Seed a sent survey for the week beginning `2026-03-29`, a saved nonempty response CSV, a question-description CSV, and their weekly log entries. Stub `qualtRics::fetch_survey()` to return zero rows with the normal column names and a valid `column_map`. Verify that the weekly re-fetch raises a clear error and preserves the hashes of both CSVs and the weekly log. Follow with a nonempty export to check that retrieval can still complete. Reuse the monthly fixture shape and give both attempts the caller-configured account. [TEST-WQL-110](#test-wql-110) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208) · [VER-WQL-301](../verification/README.md#ver-wql-301)

Weekly integration regression. The isolated run reproduced [BUG-WQL-106](../known_bugs_and_findings/README.md#bug-wql-106). The corrected replay passed 14 assertions, including the valid retry. Requirements [REQ-WQL-409](../requirements/README.md#req-wql-409) · [REQ-WQL-411](../requirements/README.md#req-wql-411). Evidence [VER-WQL-304](../verification/README.md#ver-wql-304). Source [test-Workflow_QualtricsWeeklyResponses.R](../../tests/testthat/test-Workflow_QualtricsWeeklyResponses.R).

### TEST-WQL-590

Weekly template choices and update logs use the same root for the default, the legacy argument and the explicit upload root. Two scratch roots contain different monitor IDs.

Previous label `TC-F04-010`. Requirements [REQ-GEN-104](../requirements/README.md#req-gen-104). Related records [VER-GEN-004](../verification/README.md#ver-gen-004) · [VER-WQL-305](../verification/README.md#ver-wql-305). Source [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R). Isolated offline replay passed six assertions.

### TEST-WQL-665

The reminder sender selects the current week's response file and routes all three requests to the default or selected host

Previous label `TC-F08-005`. Requirements [REQ-MQL-008](../requirements/README.md#req-mql-008). Related records [VER-MQL-008](../verification/README.md#ver-mql-008) · [VER-WQL-306](../verification/README.md#ver-wql-306) · [VER-WQL-314](../verification/README.md#ver-wql-314). Source [test-Qualtrics_DistributionHost.R](../../tests/testthat/test-Qualtrics_DistributionHost.R). Isolated offline replay passed four assertions before and after the expiry change. The earlier verification detected a row indexing mutation.

### TEST-WQL-666

**Weekly retrieval uses the caller's key and host.** Stub the Qualtrics client, CSV writes and log operations. Set synthetic caller credentials and assert that the fetch sees them and that the session retains them after both success and error. Reject credential setup calls and check that the old key and base URL arguments have been removed.

White-box unit regression. Requirements [REQ-WQL-409](../requirements/README.md#req-wql-409). Related records [BUG-WQL-105](../known_bugs_and_findings/README.md#bug-wql-105) · [VER-WQL-302](../verification/README.md#ver-wql-302). Source [test-Qualtrics_Weekly_RetrieveSurvey.R](../../tests/testthat/test-Qualtrics_Weekly_RetrieveSurvey.R).

### TEST-WQL-667

**Weekly creation waits for confirmed publication.** For April 2, 2026, use a scratch weekly log and template update marker. Replay QSF export, multipart import returning `SV-week`, activation, and publication returning HTTP 503. Check the weekly log at publication time and after the error, and require the send entry point to skip while publication is pending. Follow with a successful publication of the same survey and verify one import and one completion across the run. Offline integration regression. The original run reproduced [BUG-WQL-107](../known_bugs_and_findings/README.md#bug-wql-107). The corrected replay passed 12 assertions, including the valid retry. [REQ-WQL-412](../requirements/README.md#req-wql-412) · [VER-WQL-308](../verification/README.md#ver-wql-308) · [Test code](../../tests/testthat/test-Workflow_QualtricsWeeklyCreation.R)

Fix the clock on April 2 and try April 3 and June 14. Both dates must fail before a Qualtrics request, a pending file, or a `CreateSurvey` row. All 17 assertions passed in the extended case. [BUG-WQL-109](../known_bugs_and_findings/README.md#bug-wql-109) · [VER-GEN-308](../verification/README.md#ver-gen-308)

### TEST-WQL-668

**Generate and deliver the bundled weekly PDF.** Seed scratch weekly response and question-description CSVs, the April workbook with two monitors, the packaged weekly question shortlist and a roster with Maintainer, Admin and Analyst roles. Render the bundled template for April 2, 2026. Verify the PDF header and week-of-March-29 filename, zero send requests and an unchanged weekly log on the PDF-only call. A later call captures a single SMTP2GO request with the same PDF bytes as an attachment and the Maintainer and Admin as recipients. Return confirmed acceptance and check that exactly one `SendReport` is appended after the request. Offline integration regression. Passed 16 assertions. [REQ-GEN-020](../requirements/README.md#req-gen-020) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [VER-WQL-309](../verification/README.md#ver-wql-309) · [Test code](../../tests/testthat/test-Workflow_QualtricsWeeklyReport.R)

### TEST-WQL-669

**Retry a rejected weekly invitation.** Seed a published survey and an April snapshot with two eligible hosts. Replay accepted mailing-list and contact requests, a first distribution returning HTTP 500, and a second distribution returning HTTP 200. Verify the survey ID and both contact addresses on both attempts, byte-for-byte preservation of the log after the error, one `SendSurvey` entry after acceptance, and zero requests on a third call. Offline integration regression. Passed 10 assertions before and after the expiry change. [REQ-WQL-413](../requirements/README.md#req-wql-413) · [VER-WQL-311](../verification/README.md#ver-wql-311) · [VER-WQL-313](../verification/README.md#ver-wql-313) · [Test code](../../tests/testthat/test-Workflow_QualtricsWeeklyInvitations.R)

### TEST-WQL-670

**Historical weekly recipient selection.** Black-box offline integration regression labeled `BUG-WQL-108` in the test source. Use distinct April and May workbook rosters with the clock in May. Seed the April survey and a response from one host. Capture the mailing lists and survey IDs at the mocked Qualtrics call boundary. The invitation includes both April hosts and the reminder includes only the April nonrespondent. Both calls use the saved April survey ID. Two assertions passed. [REQ-GEN-120](../requirements/README.md#req-gen-120) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [Test code](../../tests/testthat/test-Workflow_QualtricsWeeklyInvitations.R)

## analysis_report

Analysis workflow checks use literal scratch destination paths and select the month using the report timezone. At `2026-07-01 04:30 UTC`, expect July in New York and June at fixed UTC−05. Two April templates with the same basename must produce different outputs. A file at the May destination stops both renders and is preserved. Paired boxplot chunks should knit figures and cutoff notes. The installed custom HTML and real synthetic PDF probes checked charts with spaces and a dotted directory in the output path. [REQ-ANL-201](../requirements/README.md#req-anl-201) · [REQ-ANL-202](../requirements/README.md#req-anl-202) · [VER-ANL-021](../verification/README.md#ver-anl-021) · [VER-ANL-022](../verification/README.md#ver-anl-022)

### TEST-ANL-013

**Analysis data and summaries.**

Cover assembly helpers, plot data, descriptive tables and warning/label helpers with sparse literal input. Use `0, 10, 20, NA, 500, 501` for the table and expect four eligible readings, min `0`, median `15`, max `500`. Keep values above the plot display limit in the appropriate statistics and check warning rows with their original timestamps. Supply one distinct calibrated reference value and check that it is excluded from the raw series. Check hourly/daily labels and grouping using built plot data and known keys. Use authorized tolerances or documented rounding for numerical outputs. This detects counting `NA`, excluding the boundary value, clipping before statistics and joining reference data into raw summaries. [BUG-ANL-013](../known_bugs_and_findings/README.md#bug-anl-013) · [BUG-ANL-012](../known_bugs_and_findings/README.md#bug-anl-012)

Unit plan. Previous label `UT-013`. Requirements [REQ-ANL-310](../requirements/README.md#req-anl-310) · [REQ-ANL-012](../requirements/README.md#req-anl-012) · [REQ-ANL-013](../requirements/README.md#req-anl-013) · [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-ANL-313](../requirements/README.md#req-anl-313).

The white-box helper run checked group membership and reading alignment for both frequencies and the sparse table's count, minimum, median and maximum. The table fixture also includes `500.01` for a reading just above the inclusion boundary. [Assembly tests](../../tests/testthat/test-Analysis_HelperFunction.R) · [Cutoff tests](../../tests/testthat/test-Analysis_TableCutoff.R) · [VER-ANL-024](../verification/README.md#ver-anl-024)

### TEST-ANL-109

**Monthly archive to analysis reports.**

Run `render_monthly_analysis_reports()` with real Clarity, Clarity reference, and PurpleAir scratch archives and an explicit records workbook. Put distinct values in decoy sites and the adjacent month. Feed the assembled data into the existing PM2.5 and NO2 template checks with a small expected table keyed by full device ID and site code. For one eligible three-value series, use `0, 10, 20` and independently expect a median of `10`. Put a distinct calibrated reference reading at the same site to expose leakage into the raw series. Check that the reference appears only on the calibrated side, report labels use the specified averaging period, and the intended observations survive joins. Verify the PM2.5 calibrated summary identifies and cites the PurpleAir `pm2.5_alt` estimate as ALT-CF3. This detects wrong-month files, cross-site associations, duplicated join rows and incorrect report summaries. [BUG-ANL-012](../known_bugs_and_findings/README.md#bug-anl-012) · [BUG-ANL-013](../known_bugs_and_findings/README.md#bug-anl-013) · [REQ-ANL-115](../requirements/README.md#req-anl-115)

Integration plan. Previous label `IT-009`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-ANL-012](../requirements/README.md#req-anl-012) · [REQ-ANL-313](../requirements/README.md#req-anl-313) · [REQ-ANL-115](../requirements/README.md#req-anl-115).

Passed offline as a white-box integration and report acceptance case. It checks the template summaries and plots against literal expected readings and renders both bundled PDFs through the public workflow. The case also checks the approved hourly PurpleAir raw field name. [REQ-ANL-409](../requirements/README.md#req-anl-409) · [Replay script](../verification/TEST-ANL-109.R) · [VER-ANL-026](../verification/README.md#ver-anl-026)

### TEST-ANL-585

Both real monthly loaders return B metadata/reference identities. Detects analysis drops records argument or mixes references.

Previous label `TC-F04-005`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Recorded status. Real synthetic archive regression passed; BUG-GEN-017 attachment explicit.

The isolated replay at `5c4d5e0` passed all six assertions with the real loaders, scratch workbooks and archive files. [VER-ANL-028](../verification/README.md#ver-anl-028)

### TEST-ANL-586

Analysis renderer forwards B to both loaders, A when omitted. Detects renderer loses override/default.

Previous label `TC-F04-006`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Recorded status. Regression passed with rendering boundary stubbed.

The isolated replay at `f9b0e09` passed all four assertions for explicit workbook B and environment workbook A. [VER-ANL-028](../verification/README.md#ver-anl-028)

### TEST-ANL-741

Daily device plot shows the correctly labeled 35 reference and caption

Previous label `TC-F12-001`. Requirements [REQ-ANL-012](../requirements/README.md#req-anl-012). Related records [VER-ANL-012](../verification/README.md#ver-anl-012). Source [test-Analysis_AveragingLabels.R](../../tests/testthat/test-Analysis_AveragingLabels.R). Recorded status. Regression passed.

### TEST-ANL-742

Daily site comparison shows the same reference and caption

Previous label `TC-F12-002`. Requirements [REQ-ANL-012](../requirements/README.md#req-anl-012). Related records [VER-ANL-012](../verification/README.md#ver-anl-012). Source [test-Analysis_AveragingLabels.R](../../tests/testthat/test-Analysis_AveragingLabels.R). Recorded status. Regression passed.

### TEST-ANL-743

Hour-of-day plot keeps the 35 reference and explicitly labels the 24-hour period

Previous label `TC-F12-003`. Requirements [REQ-ANL-012](../requirements/README.md#req-anl-012). Related records [VER-ANL-012](../verification/README.md#ver-anl-012). Source [test-Analysis_AveragingLabels.R](../../tests/testthat/test-Analysis_AveragingLabels.R). Recorded status. Regression and sample plot render passed.

### TEST-ANL-744

Day-of-week plot keeps the same reference and caption

Previous label `TC-F12-004`. Requirements [REQ-ANL-012](../requirements/README.md#req-anl-012). Related records [VER-ANL-012](../verification/README.md#ver-anl-012). Source [test-Analysis_AveragingLabels.R](../../tests/testthat/test-Analysis_AveragingLabels.R). Recorded status. Regression passed.

### TEST-ANL-745

NO2 raw and calibrated descriptive calls supply hourly labels for their one-hour inputs

Previous label `TC-F12-005`. Requirements [REQ-ANL-012](../requirements/README.md#req-anl-012). Related records [VER-ANL-012](../verification/README.md#ver-anl-012). Source [test-Analysis_AveragingLabels.R](../../tests/testthat/test-Analysis_AveragingLabels.R). Recorded status. Regression passed and both label mutations detected.

### TEST-ANL-761

A reading of 500 contributes to the count and summary statistics

Previous label `TC-F13-001`. Requirements [REQ-ANL-013](../requirements/README.md#req-anl-013). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed.

### TEST-ANL-762

Daily device and site plots report each reading with its original timestamp and identity

Previous label `TC-F13-002`. Requirements [REQ-ANL-013](../requirements/README.md#req-anl-013). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed.

### TEST-ANL-763

Hourly plot groups list readings strictly above 500 and omit the warning when none qualify

Exactly 500 is listed in the plot warning and omitted from the higher-threshold warning

Previous label `TC-F13-003`. Requirements [REQ-ANL-013](../requirements/README.md#req-anl-013). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed.

### TEST-ANL-764

Both template chunks place the paired boxplot warning list below the figure

Both templates print the two warning thresholds and their readings below the exported figure

Previous label `TC-F13-004`. Requirements [REQ-ANL-013](../requirements/README.md#req-anl-013) · [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-ANL-202](../requirements/README.md#req-anl-202). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed. Passed offline White-box regression and template knit.

### TEST-ANL-765

Both plots in a two-column row are represented when a NULL placeholder is skipped

Previous label `TC-F13-005`. Requirements [REQ-ANL-013](../requirements/README.md#req-anl-013). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed.

### TEST-ANL-766

When every reading exceeds 500, the summary can be printed with count zero and blank statistics

Previous label `TC-F13-006`. Requirements [REQ-ANL-013](../requirements/README.md#req-anl-013). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed.

### TEST-ANL-767

Hour-of-day boxes and mean lines include above-range readings, with a display maximum of 60 and a strict warning boundary

Previous label `TC-F13-007`. Requirements [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-ANL-202](../requirements/README.md#req-anl-202). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed. Passed offline White-box regression and template knit.

### TEST-ANL-768

Day-of-week boxes and mean lines preserve the observations above the display maximum

Previous label `TC-F13-008`. Requirements [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-ANL-202](../requirements/README.md#req-anl-202). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed. Passed offline White-box regression and template knit.

### TEST-ANL-769

Both paired boxes use their full input and each above-range reading appears once in the notes

Previous label `TC-F13-009`. Requirements [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-ANL-202](../requirements/README.md#req-anl-202). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_TableCutoff.R](../../tests/testthat/test-Analysis_TableCutoff.R). Recorded status. Regression passed. Passed offline White-box regression and template knit.

### TEST-ANL-770

Default and selected hour and weekday groups use the converted clock, including the out-of-range timestamp

Previous label `TC-F13-010`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-ANL-771

Daily device and site-comparison plots use the selected calendar date

Previous label `TC-F13-011`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-ANL-773

Analysis forwards the selected timezone to both templates and selects the archive month by the report clock. Check that both destinations use that month under `CSV/Analysis-Report/`.

Previous label `TC-F13-013`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-ANL-201](../requirements/README.md#req-anl-201). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed. Passed offline White-box regression.

The isolated replay at `f9b0e09` passed all seven assertions, including both report month destinations and the invalid-timezone guard. [VER-ANL-028](../verification/README.md#ver-anl-028)

### TEST-ANL-777

Paired plots retain both series for ordinary sensors and only the calibrated series and warnings for reference monitors

Previous label `TC-F13-017`. Requirements [REQ-ANL-313](../requirements/README.md#req-anl-313). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_ReferenceSeries.R](../../tests/testthat/test-Analysis_ReferenceSeries.R). Recorded status. Regression passed.

### TEST-ANL-778

A daily reference plot accepts a calibrated field by itself and identifies the series in the legend

Previous label `TC-F13-018`. Requirements [REQ-ANL-313](../requirements/README.md#req-anl-313). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_ReferenceSeries.R](../../tests/testthat/test-Analysis_ReferenceSeries.R). Recorded status. Regression passed.

### TEST-ANL-779

Both templates place the note above the statistics and exclude references from raw tables, paired plots, and daily device trends

Previous label `TC-F13-019`. Requirements [REQ-ANL-313](../requirements/README.md#req-anl-313). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_ReferenceSeries.R](../../tests/testthat/test-Analysis_ReferenceSeries.R). Recorded status. Regression passed.

### TEST-ANL-780

A reference-only analysis can print its raw table with zero rows

Previous label `TC-F13-020`. Requirements [REQ-ANL-313](../requirements/README.md#req-anl-313). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Analysis_ReferenceSeries.R](../../tests/testthat/test-Analysis_ReferenceSeries.R). Recorded status. Regression passed.

### TEST-ANL-804

TEST-ANL-804 uses the existing synthetic analysis report check. In Pandoc output for the PM2.5 template, the first paragraph under the calibrated daily statistics heading must identify ALT-CF3 and the `pm2.5_alt` field. The paragraph must link to PurpleAir's field documentation and the Wallace et al. paper. .

Previous label `TC-F15-004`. Requirements [REQ-ANL-115](../requirements/README.md#req-anl-115). Related records [VER-GEN-015](../verification/README.md#ver-gen-015). Recorded status. Knit and hyperlink checks passed.

### TEST-ANL-865

A scratch installation supplies all six templates. The analysis smoke test renders in a separate working directory and routes a custom override correctly.

Previous label `TC-F18-005`. Requirements [REQ-GEN-018](../requirements/README.md#req-gen-018) · [REQ-ANL-202](../requirements/README.md#req-anl-202). Related records [VER-GEN-018](../verification/README.md#ver-gen-018). Relevant test code [test-Report_TemplatePaths.R](../../tests/testthat/test-Report_TemplatePaths.R). Recorded status. Installed package check passed. Passed Windows unit and installed render checks.

The replay at `eee8771` passed with an actual scratch installation and synthetic April archives from `TEST-ANL-109`. It rendered two bundled PDFs, then a configured PM2.5 HTML override with a plot and the bundled NO₂ fallback PDF. A passive render trace checked the template paths and hashes. [Replay script](../verification/TEST-ANL-865.R) · [VER-ANL-027](../verification/README.md#ver-anl-027)

### TEST-ANL-908

An omitted monthly analysis date selects the present month in the reporting timezone for both loaders.

Previous label `TC-F20-008`. Requirements [REQ-GEN-120](../requirements/README.md#req-gen-120). Related records [VER-GEN-020](../verification/README.md#ver-gen-020). Source [test-Workflow_Dates.R](../../tests/testthat/test-Workflow_Dates.R). Recorded status. Offline regression passed.

The isolated replay at `f9b0e09` confirmed that both monthly loaders received December 1, 2026 and `Pacific/Auckland` when the date was omitted. [VER-ANL-028](../verification/README.md#ver-anl-028)

The portable case fixes the package clock at April 30, 2026 12:30 UTC. Both loaders must receive May 1, when the report clock is `Pacific/Auckland` and the session clock is UTC. [VER-GEN-311](../verification/README.md#ver-gen-311)

### TEST-ANL-971

**Configure the analysis report directory during setup.**

Use scripted answers against scratch upload roots. Check that setup offers to create `CSV/Analysis-Report` for an accepted root, that the answer controls creation, and that setup skips the offer when the prior root is retained.

Previous label `TC-AR-001`. Requirements [REQ-ANL-201](../requirements/README.md#req-anl-201). Related records [VER-ANL-021](../verification/README.md#ver-anl-021). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Passed offline White-box regression.

The closeout replay passed all eight assertions for accepting, declining and retaining the upload root. [VER-ANL-029](../verification/README.md#ver-anl-029)

### TEST-ANL-972

**Provision the analysis report directory directly.**

Exercise the direct folder setup with a scratch upload root. Check that it creates `CSV/Analysis-Report` and preserves an existing April report on rerun.

Previous label `TC-AR-002`. Requirements [REQ-ANL-201](../requirements/README.md#req-anl-201). Related records [VER-ANL-021](../verification/README.md#ver-anl-021). Source [test-Setup_Environment.R](../../tests/testthat/test-Setup_Environment.R). Recorded status. Passed offline White-box regression.

The closeout replay passed both assertions, including preservation of the earlier report. [VER-ANL-029](../verification/README.md#ver-anl-029)

### TEST-ANL-973

**Site order and device alignment.** A white-box unit regression checks the literal metadata, daily and hourly order for a fixture containing the priority sites, a reference, two monitor types and park and non-park sites. Reversing input groups yields the same result. Distinct readings at both frequencies detect swapped devices or frequency lists. [REQ-ANL-408](../requirements/README.md#req-anl-408) · [BUG-ANL-024](../known_bugs_and_findings/README.md#bug-anl-024) · [Test source](../../tests/testthat/test-Analysis_HelperFunction.R) · [VER-ANL-024](../verification/README.md#ver-anl-024)

### TEST-ANL-974

**PurpleAir frequency-specific column names.** A white-box unit regression calls the public monthly PurpleAir loader with stubbed archive and metadata readers. For daily `pm2.5_atm = 8` and `pm2.5_alt = 7`, expect the 24-hour names. For hourly `pm2.5_atm = 13` and `pm2.5_alt = 11`, expect the one-hour names. Check each output row and the retained source columns exactly. [REQ-ANL-409](../requirements/README.md#req-anl-409) · [BUG-ANL-025](../known_bugs_and_findings/README.md#bug-anl-025) · [Test source](../../tests/testthat/test-Analysis_CalculateMain.R) · [VER-ANL-025](../verification/README.md#ver-anl-025)

## instant_report

Timezone and completeness tests distinguish a UTC archive calendar from the local report request window. Check exact DST boundary instants, per-field expected hours, duplicates and zero values, and the 75% completeness boundary. Distinguish missing observations from a consecutive run of recorded missing values. [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-INR-010](../requirements/README.md#req-inr-010) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-114](../requirements/README.md#req-inr-114)

**Approval before creating a new integration case.** Provide the test ID, the entry point and relevant code, a concrete example with expected results, each mocked call and response, and the files the test reads or writes. End the turn with that review and wait for approval before creating the case. Use the same pause for decisions on bugs, findings, and inconsistencies, with evidence and an example of the affected behavior. [TEST-GEN-901](#test-gen-901) · [INFO-INR-001](<../other information/README.md#info-inr-001>)

### TEST-INR-009

**Archive completeness arithmetic.**

Call `check_archive_field_completeness()` directly with four expected UTC hours. Three distinct covered hours gives `Miss: 25.00 %`. Repeat an existing timestamp, permute rows and add an off-grid or next-period timestamp. None changes coverage. Replace a missing value with zero at the missing hour to get `Full`. Test an absent field versus an empty measured series, malformed timestamps and invalid grid inputs as defined. This detects naive row counts, duplicate inflation and incorrect treatment of zero. [BUG-INR-014](../known_bugs_and_findings/README.md#bug-inr-014)

White-box unit regression for the distinct-hour denominator and row permutation. Previous label `UT-009`. [Test code](../../tests/testthat/test-Archive_Completeness.R) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [VER-INR-018](../verification/README.md#ver-inr-018)

### TEST-INR-010

**Prolonged runs.**

Call `find_prolonged_hourly_runs()` directly with typed hourly timestamps. A constant run covering hours `0` through `12` lasts 12 hours and does not qualify. Hours `0` through `13` lasts 13 hours and qualifies. A gap above one hour splits a run even when values match. Test matching observed `NA` values under the documented run behavior and include separate zero and ordinary equal-value cases. This detects substituting a record count for elapsed hours or bridging gaps. [REQ-INR-114](../requirements/README.md#req-inr-114)

White-box unit regression for elapsed duration, exact run start and end, and recorded NA handling. Previous label `UT-010`. [Test code](../../tests/testthat/test-Report_ProlongedSequences.R) · [REQ-INR-114](../requirements/README.md#req-inr-114) · [VER-INR-018](../verification/README.md#ver-inr-018)

### TEST-INR-011

**Clarity QA and headers.**

Test `test_sensor_malfunction_result_report_clarity()`, `test_full_headers_report_clarity()` and the archive coverage adapter with small frames and distinct device IDs. Use `60, 61` °C, `101, 102` percent for raw internal humidity, and `100, 101` for PM2.5. Expect only the higher member of each pair to be flagged. For 20 ascending readings, 19 increase over a preceding reading, or exactly 95%. Repeating the last value yields 18 increases out of 20 and no flag. An interior missing value removes the two affected comparisons while the denominator remains 20. Check missing columns, out-of-order and duplicate instants, and exact missing hours. This detects inclusive spike cutoffs, a wrong trend denominator or reading the wrong sensor. [SOP revision 5](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v5 Full Automation.docx>) · [BUG-INR-005](../known_bugs_and_findings/README.md#bug-inr-005) · [BUG-INR-006](../known_bugs_and_findings/README.md#bug-inr-006)

Black-box unit cases for documented provider QA and header contracts, plus a white-box regression for sensor selection by exact ID. Previous label `UT-011`. [Test code](../../tests/testthat/test-Report_HelperClarity.R) · [REQ-INR-005](../requirements/README.md#req-inr-005) · [REQ-INR-006](../requirements/README.md#req-inr-006) · [REQ-INR-011](../requirements/README.md#req-inr-011) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-308](../requirements/README.md#req-inr-308) · [VER-INR-018](../verification/README.md#ver-inr-018)

### TEST-INR-012

**PurpleAir QA and headers.**

Apply the approved PM2.5, trend and prolonged-run examples to `test_sensor_malfunction_result_report_purpleAir()` with epoch inputs. Use the PurpleAir help for its own temperature and humidity thresholds. Add a small daily or hourly grid for `test_full_timestamp_range_report_purpleAir()` with a known missing instant and duplicate. Check both logical and missing-count outputs. Exercise exact headers and the per-sensor archive adapter. This detects the wrong timestamp representation, a provider-inappropriate unit or a duplicate counted as a new timestamp. [PurpleAir QA help](../../man/test_sensor_malfunction_result_report_purpleAir.Rd) · [Range helper](../../man/test_full_timestamp_range_report_purpleAir.Rd)

Black-box unit cases for documented provider QA, timestamp coverage and header contracts, plus a white-box regression for sensor selection by exact ID. Previous label `UT-012`. [Test code](../../tests/testthat/test-Report_HelperPurpleAir.R) · [REQ-INR-011](../requirements/README.md#req-inr-011) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-114](../requirements/README.md#req-inr-114) · [REQ-INR-308](../requirements/README.md#req-inr-308) · [REQ-INR-309](../requirements/README.md#req-inr-309) · [VER-INR-018](../verification/README.md#ver-inr-018)

### TEST-INR-107

**Archive data to instant-report completeness.**

Use real scratch archive files and run both instant report entry points with simulated provider status and history. Capture the archive summary passed to the report and check the resulting missing-only color in the actual template. A March UTC grid has 31 × 24 = 744 hours. For one field, 558 distinct covered hours gives 25.00% missing and yellow. At 557 covered hours, 187 ÷ 744 gives 25.13% missing when rounded to two decimals, so the color is red. Include a genuine zero in the covered rows and a missing measurement, duplicate, off-grid timestamp, and next-month timestamp among the other rows. A row permutation or added duplicate must leave the coverage unchanged. This detects row counting, use of the local DST denominator for the archive, or a strict boundary where equality is yellow. [BUG-INR-010](../known_bugs_and_findings/README.md#bug-inr-010) · [BUG-INR-014](../known_bugs_and_findings/README.md#bug-inr-014)

Offline integration regression. Clarity and PurpleAir each passed with the original archive and with rows reversed and an extra duplicate added. Both cases check the UTC archive percentages, the actual section 3.1 cell colors, and the Eastern history request bounds. Previous label `IT-007`. [Clarity test code](../../tests/testthat/test-Report_ClarityArchiveCompleteness.R) · [PurpleAir test code](../../tests/testthat/test-Report_PurpleAirArchiveCompleteness.R) · [VER-INR-021](../verification/README.md#ver-inr-021) · [VER-INR-022](../verification/README.md#ver-inr-022) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-010](../requirements/README.md#req-inr-010).

### TEST-INR-108

**Report timezone and measurement handoff.**

Use a March archive and reference date `2026-04-02` for both instant entry points. With `America/New_York`, March starts at `2026-03-01T05:00:00Z` and April starts at `2026-04-01T04:00:00Z`, giving 743 elapsed hours for the query. With fixed `UTC-05:00`, both endpoints are at `05:00Z` and the interval is 744 hours. Verify the provider request and the view passed to the renderer against those independent offsets. Use the existing fall-back regression as a starting point for distinct instants with the same displayed hour. In a Clarity measurement case, carry Celsius `60` and `61` and raw internal humidity `101` and `102` through QA into the report inputs. Expect only the larger reading in each pair to qualify as a spike under the defaults and keep the original units and values. This detects fixed-offset substitution, time grouping before conversion, relabeling a temperature conversion, or a boundary comparison error. [BUG-ANL-013](../known_bugs_and_findings/README.md#bug-anl-013) · [BUG-INR-005](../known_bugs_and_findings/README.md#bug-inr-005) · [BUG-INR-006](../known_bugs_and_findings/README.md#bug-inr-006)

Offline integration regression. Both cases passed for explicit `America/New_York` and the omitted timezone argument. Clarity checks the exact UTC requests, QA summaries for both sensors, raw temperature and humidity in the renderer inputs, and the Celsius plot's timezone, wall times, and built values. PurpleAir checks the exact UTC requests, the status table's Last seen display, and the PM2.5 plot's timezone, wall times, and built `pm2.5_alt` values. Previous label `IT-008`. [Clarity test code](../../tests/testthat/test-Report_ClarityTimezoneMeasurements.R) · [PurpleAir test code](../../tests/testthat/test-Report_PurpleAirTimezone.R) · [VER-INR-023](../verification/README.md#ver-inr-023) · [VER-INR-024](../verification/README.md#ver-inr-024) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-INR-005](../requirements/README.md#req-inr-005) · [REQ-INR-006](../requirements/README.md#req-inr-006).

### TEST-INR-587

Both reports select B while environment remains A during/after metadata read. Detects report ignores argument or mutates global environment.

Previous label `TC-F04-007`. Requirements [REQ-GEN-004](../requirements/README.md#req-gen-004). Related records [VER-GEN-004](../verification/README.md#ver-gen-004). Source [test-Records_Folder.R](../../tests/testthat/test-Records_Folder.R). Recorded status. First-read regression passed; late reads inspected; PDF not executed.

### TEST-INR-601

Raw/value temperature metric names return only 60.1 and 70 as spikes from -5, 25, 59.9, 60, 60.1, 70, NA. Detects fahrenheit numeric cutoff or non-strict boundary; value conversion.

Previous label `TC-F05-001`. Requirements [REQ-INR-005](../requirements/README.md#req-inr-005). Related records [VER-INR-005](../verification/README.md#ver-inr-005). Source [test-Clarity_Temperature.R](../../tests/testthat/test-Clarity_Temperature.R). Recorded status. Regression passed; cutoff and boundary mutants detected.

### TEST-INR-602

Explicit Celsius cutoff is respected and spike values retain their input units. Detects ignored override or implicit conversion.

Previous label `TC-F05-002`. Requirements [REQ-INR-005](../requirements/README.md#req-inr-005). Related records [VER-INR-005](../verification/README.md#ver-inr-005). Source [test-Clarity_Temperature.R](../../tests/testthat/test-Clarity_Temperature.R). Recorded status. Regression passed; inclusive-boundary mutant detected.

### TEST-INR-603

PM/NO2 defaults still flag only values strictly above 100. Detects unrelated variable threshold changed.

Previous label `TC-F05-003`. Requirements [REQ-INR-005](../requirements/README.md#req-inr-005). Related records [VER-INR-005](../verification/README.md#ver-inr-005). Source [test-Clarity_Temperature.R](../../tests/testthat/test-Clarity_Temperature.R). Recorded status. Regression passed; inclusive-boundary mutant detected.

### TEST-INR-604

Real template temperature plot labels degrees C and preserves negative/high Celsius values. Detects fahrenheit label, Fahrenheit conversion, or fixed-limit clipping.

Previous label `TC-F05-004`. Requirements [REQ-INR-005](../requirements/README.md#req-inr-005). Related records [VER-INR-005](../verification/README.md#ver-inr-005). Source [test-Clarity_Temperature.R](../../tests/testthat/test-Clarity_Temperature.R). Recorded status. Source-template regression passed without skip; label and clipping mutants detected; full PDF untested.

### TEST-INR-621

From 99, 100, 100.5, 101, 101.1, 102 and NA, the 101% default flags 101.1 and 102. Detects fallback to 100, inclusive cutoff, missing value flagged.

Previous label `TC-F06-001`. Requirements [REQ-INR-006](../requirements/README.md#req-inr-006). Related records [VER-INR-006](../verification/README.md#ver-inr-006). Source [test-Clarity_Humidity.R](../../tests/testthat/test-Clarity_Humidity.R). Recorded status. Regression passed and inclusive boundary mutation detected.

### TEST-INR-622

With a 102% override, only 102.1 qualifies among 100.5, 101.5, 102 and 102.1. Detects override bypassed or comparison made inclusive.

Previous label `TC-F06-002`. Requirements [REQ-INR-006](../requirements/README.md#req-inr-006). Related records [VER-INR-006](../verification/README.md#ver-inr-006). Source [test-Clarity_Humidity.R](../../tests/testthat/test-Clarity_Humidity.R). Recorded status. Regression passed and hard-coded threshold mutation detected.

### TEST-INR-623

From 100, 100.5, 101 and 101.1, existing `Humidity` naming flags 101.1, and an unclassified column flags 100.5, 101 and 101.1. Detects regression in existing recognition or generic fallback.

Previous label `TC-F06-003`. Requirements [REQ-INR-006](../requirements/README.md#req-inr-006). Related records [VER-INR-006](../verification/README.md#ver-inr-006). Source [test-Clarity_Humidity.R](../../tests/testthat/test-Clarity_Humidity.R). Recorded status. Regression passed.

### TEST-INR-701

Clarity tables show green at 100%, yellow just above and at 75%, and red below

Previous label `TC-F10-001`. Requirements [REQ-INR-010](../requirements/README.md#req-inr-010). Related records [VER-INR-010](../verification/README.md#ver-inr-010). Source [test-Report_CompletenessColors.R](../../tests/testthat/test-Report_CompletenessColors.R). Recorded status. Regression passed and equality mutation detected.

### TEST-INR-702

PurpleAir tables show the same cutoff

Previous label `TC-F10-002`. Requirements [REQ-INR-010](../requirements/README.md#req-inr-010). Related records [VER-INR-010](../verification/README.md#ver-inr-010). Source [test-Report_CompletenessColors.R](../../tests/testthat/test-Report_CompletenessColors.R). Recorded status. Regression passed and equality mutation detected.

### TEST-INR-703

Clarity mixed issues and malformed summaries are red

Previous label `TC-F10-003`. Requirements [REQ-INR-010](../requirements/README.md#req-inr-010). Related records [VER-INR-010](../verification/README.md#ver-inr-010). Source [test-Report_CompletenessColors.R](../../tests/testthat/test-Report_CompletenessColors.R). Recorded status. Regression passed and mixed-issue mutation detected.

### TEST-INR-704

PurpleAir mixed issues and malformed summaries are red

Previous label `TC-F10-004`. Requirements [REQ-INR-010](../requirements/README.md#req-inr-010). Related records [VER-INR-010](../verification/README.md#ver-inr-010). Source [test-Report_CompletenessColors.R](../../tests/testthat/test-Report_CompletenessColors.R). Recorded status. Regression passed and mixed-issue mutation detected.

### TEST-INR-772

QA distinguishes repeated wall times and counts hourly samples in months with offset changes

Previous label `TC-F13-012`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-INR-774

Both instant templates plot the original instants in the chosen timezone and label the datetime axis accordingly

Previous label `TC-F13-014`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-INR-776

Both instant entry points use the local month at the provider boundary and knit actual report templates with the selected timezone

Previous label `TC-F13-016`. Requirements [REQ-GEN-213](../requirements/README.md#req-gen-213). Related records [VER-ANL-013](../verification/README.md#ver-anl-013). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-INR-781

Duplicate rows, including equivalent timestamps with different offsets, cover one hour

Previous label `TC-F14-001`. Requirements [REQ-INR-014](../requirements/README.md#req-inr-014). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Archive_Completeness.R](../../tests/testthat/test-Archive_Completeness.R). Recorded status. Regression passed.

### TEST-INR-782

Hours outside the archive window and invalid or off-grid timestamps are excluded

Previous label `TC-F14-002`. Requirements [REQ-INR-014](../requirements/README.md#req-inr-014). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Archive_Completeness.R](../../tests/testthat/test-Archive_Completeness.R). Recorded status. Regression passed.

### TEST-INR-783

Each field covers an hour if any row there has a nonmissing measurement

Previous label `TC-F14-003`. Requirements [REQ-INR-014](../requirements/README.md#req-inr-014). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Archive_Completeness.R](../../tests/testthat/test-Archive_Completeness.R). Recorded status. Regression passed.

### TEST-INR-784

Absent fields return `Null`, and present fields in an empty table report 100% missing

Previous label `TC-F14-004`. Requirements [REQ-INR-014](../requirements/README.md#req-inr-014). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Archive_Completeness.R](../../tests/testthat/test-Archive_Completeness.R). Recorded status. Regression passed.

### TEST-INR-785

Both instant report entry points give the correct archived percentage for the UTC month and render their templates

Previous label `TC-F14-005`. Requirements [REQ-INR-014](../requirements/README.md#req-inr-014). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Report_Timezone.R](../../tests/testthat/test-Report_Timezone.R). Recorded status. Regression passed.

### TEST-INR-786

Two identical values, zeros, or recorded missing values 13 hours apart leave 12 unobserved hours and form no long run. Check both providers.

Previous label `TC-F14-006`. Requirements [REQ-INR-114](../requirements/README.md#req-inr-114). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Report_ProlongedSequences.R](../../tests/testthat/test-Report_ProlongedSequences.R). Recorded status. Offline regression passed.

### TEST-INR-787

Fourteen consecutive hourly readings span 13 elapsed hours. Two such groups separated by an unobserved hour produce two runs. A group spanning exactly 12 hours produces zero flags. A consecutive group of explicitly missing values follows the same threshold.

Previous label `TC-F14-007`. Requirements [REQ-INR-114](../requirements/README.md#req-inr-114). Related records [VER-INR-014](../verification/README.md#ver-inr-014). Source [test-Report_ProlongedSequences.R](../../tests/testthat/test-Report_ProlongedSequences.R). Recorded status. Offline regression passed.

### TEST-INR-803

An instant report finds the archived daily and hourly files only for the matching sensor

Previous label `TC-F15-003`. Requirements [REQ-GEN-015](../requirements/README.md#req-gen-015). Related records [VER-GEN-015](../verification/README.md#ver-gen-015). Source [test-PurpleAir_IDRange.R](../../tests/testthat/test-PurpleAir_IDRange.R). Recorded status. Regression passed.

### TEST-INR-804

**Clarity status table layout.** White-box integration regression for the bundled template and `flextable`. Pass synthetic `StatusCheck` data with an ordinary device ID and the reported `A6GWT63H, DeviceID not fetchable` label through the current-status and alarm-history chunks. Require the three intended lines and the intact ordinary ID. Compared to the same tables with only ordinary IDs, allow up to 15% growth in the Device ID width and require at least 90% of each other column's width as portable regression thresholds. A separate PDF acceptance replay checks that all three lines fit before Code and that `Communication` ends before `Internal Sensors` starts. Both checks use synthetic inputs. [Test code](../../tests/testthat/test-Report_ClarityStatusLayout.R) · [PDF replay](../verification/BUG-INR-015.R) · [REQ-INR-318](../requirements/README.md#req-inr-318) · [BUG-INR-015](../known_bugs_and_findings/README.md#bug-inr-015) · [VER-INR-015](../verification/README.md#ver-inr-015)

### TEST-INR-805

**Clarity archive completeness column widths.** White-box integration regression for the bundled section 3.1 table and a rendered PDF acceptance replay. Use synthetic tracking codes with green `Full`, yellow missing-only and red `Null` cells. Verify the exact codes and status colors, enough width for the Code heading and values, a positive gap before Time and a table within the printable page. Check the colored cell edges in the rendered PDF because the PDF text layer can include letters covered by a neighboring fill. Include a wider synthetic code to exercise sizing from the data. [Test code](../../tests/testthat/test-Report_ClarityCompletenessLayout.R) · [PDF replay](../verification/BUG-INR-016.R) · [REQ-INR-319](../requirements/README.md#req-inr-319) · [BUG-INR-016](../known_bugs_and_findings/README.md#bug-inr-016) · [VER-INR-016](../verification/README.md#ver-inr-016)

### TEST-INR-806

**PurpleAir archive headers reach Instant Report Table 3.** Offline integration regression for `generate_purple_air_instant_report()` and the real archive and workbook readers. Write March archive CSVs with complete headers for sensor `12345`, and omit `sensor_index` from the daily file and `time_stamp` from the hourly file for sensor `123456`. With a reference date of April 2, 2026, both files should be labeled `Exist` for each sensor. The complete sensor should have `Normal` in both header cells, while the two incomplete files should show `Missing`. Verify the exact sensor IDs and request counts. Return synthetic status and history from the provider stubs and capture `params$myData$ArchiveTest` at the render boundary. [REQ-INR-308](../requirements/README.md#req-inr-308) · [BUG-INR-018](../known_bugs_and_findings/README.md#bug-inr-018)

The baseline failed on the daily header result for sensor `123456`. All eight assertions passed after the generator required both headers. [Test code](../../tests/testthat/test-Report_GeneratePurpleAir.R) · [VER-INR-019](../verification/README.md#ver-inr-019)

### TEST-INR-807

**Clarity Table 3 requires all eight measurement headers per frequency.** Offline integration regression through `generate_clarity_instant_report()` with a real temporary tracking workbook and ten March archive CSVs. One sensor has both complete files. For each of the other four sensors, both files omit exactly one of raw PM2.5, raw NO₂, calibrated temperature, or calibrated humidity. Assert the five device IDs and site codes, `Exist` for all files, `Normal` for the complete files, and `Missing` for each single omission. Mock one organization status request with five device statuses and one history request with one hourly reading per sensor. Capture `params$myData$ArchiveCheck` at the render boundary. [REQ-INR-308](../requirements/README.md#req-inr-308) · [BUG-INR-019](../known_bugs_and_findings/README.md#bug-inr-019)

The baseline failed the eight assertions for incomplete files. All 17 assertions passed after the fix. [Test code](../../tests/testthat/test-Report_GenerateClarity.R) · [VER-INR-020](../verification/README.md#ver-inr-020)

The extended case adds one legacy hourly CSV with only ID and timestamp headers and one current-format hourly CSV with all headers and no rows. Their valid daily archives allow the report to continue. Table 3 reports `Missing` and `Normal` respectively, with zero hourly coverage for both. All 20 assertions passed. [BUG-INR-022](../known_bugs_and_findings/README.md#bug-inr-022) · [VER-GEN-308](../verification/README.md#ver-gen-308)

### TEST-INR-808

**Clarity Appendix B samples up to five archive rows per sensor.** Offline integration regression through the public Clarity report generator and the bundled Appendix B table code. Use a local tracking workbook, March hourly files with eight rows for `DTEST001` and three for `DTEST002`, and synthetic status and history. Evaluate the captured report input twice with scoped seeds `101` and `202`. Each table must have five distinct rows from the larger archive and all three rows from the smaller archive. Verify each selected sensor, timestamp, and set of measurements against the source row, including Eastern daylight-time conversion. The larger archive's selections must differ between the two seeds. [REQ-GEN-220](../requirements/README.md#req-gen-220) · [BUG-INR-020](../known_bugs_and_findings/README.md#bug-inr-020)

The approved offline case passed all 28 assertions. [Test code](../../tests/testthat/test-Report_ClarityAppendixB.R) · [VER-INR-025](../verification/README.md#ver-inr-025)

### TEST-INR-809

**PurpleAir Appendix B samples up to five archive rows per sensor.** Offline integration regression through the public PurpleAir report generator and the bundled Appendix B table code. Use a temporary workbook and March hourly CSVs with eight rows for `12345` and three for `123456`. Mock one batched status request and one hourly history request per sensor with values distinct from the archive. Evaluate the captured report inputs with seeds `101` and `202`. Each table must keep both full sensor IDs, five distinct rows from the larger archive, all three from the smaller archive, and the correct timestamp, raw and calibrated PM2.5, temperature, and humidity for every selected row. Both seeds must yield different selections from the larger archive. [REQ-GEN-220](../requirements/README.md#req-gen-220) · [BUG-INR-021](../known_bugs_and_findings/README.md#bug-inr-021)

The approved offline case passed all 22 assertions. [Test code](../../tests/testthat/test-Report_PurpleAirAppendixB.R) · [VER-INR-026](../verification/README.md#ver-inr-026)

### TEST-INR-810

**Clarity Instant Report PDF at the default output path.** Offline acceptance case through `generate_clarity_instant_report()` and its normal renderer. With April 2, 2026 as the reference date in `America/New_York`, use a temporary tracking workbook for `DTEST001` at `LAB1`, real March daily and hourly CSVs, and synthetic Clarity status and history. Require a readable `CSV/Instant-Report/2026-04/Status of Clarity sensors - 2026-04-02.pdf` with the sensor and site code, QA and completeness sections, both appendices, and `2026-03-08T03:00:00-04:00` in the Appendix B Time column. Verify before and after hashes for the workbook, archive files, and bundled template. [REQ-INR-320](../requirements/README.md#req-inr-320) · [REQ-GEN-213](../requirements/README.md#req-gen-213)

The approved case passed and produced a two-page PDF. [Acceptance script](../verification/TEST-INR-810.R) · [VER-INR-027](../verification/README.md#ver-inr-027)

### TEST-INR-811

**PurpleAir Instant Report PDF at the default output path.** Offline acceptance case through `generate_purple_air_instant_report()` and its normal renderer. With April 2, 2026 as the reference date in `America/New_York`, use a temporary tracking workbook for `123456` at `LAB1`, real March daily and hourly CSVs, and synthetic status and history. Require a readable `CSV/Instant-Report/2026-04/Status of Purple Air sensors - 2026-04-02.pdf` with the full sensor ID and site code, QA and archived completeness sections, both appendices, and `2026-03-08T03:00:00-04:00` in the Appendix B Time column. Verify before and after hashes for the workbook, archive files, and bundled template. [REQ-INR-320](../requirements/README.md#req-inr-320) · [REQ-GEN-213](../requirements/README.md#req-gen-213)

The approved case passed and produced a two-page PDF. [Acceptance script](../verification/TEST-INR-811.R) · [VER-INR-028](../verification/README.md#ver-inr-028)

### TEST-INR-812

**Instant Report date and archive validation.** Shared offline integration case for the Clarity and PurpleAir public generators. Supply a valid temporary workbook and one readable April hourly archive for each provider. A malformed date, a future date, and an April 2, 2026 reference date with no March archive each produce their specific error. Count any calls to provider status, history, or the renderer. Compare the temporary file and directory inventory and workbook, CSV, and log hashes after each attempt. All six attempts must stop with zero provider or renderer calls and an identical scratch snapshot. [REQ-GEN-120](../requirements/README.md#req-gen-120) · [TEST-GEN-907](#test-gen-907)

The approved offline case passed all 21 assertions. [Test code](../../tests/testthat/test-Report_InstantDateGuards.R) · [VER-INR-029](../verification/README.md#ver-inr-029)

The extended case supplies a March Clarity archive containing only headers. It expects a no-usable-measurements error, zero provider or renderer calls, and the same scratch snapshot. All 24 assertions passed. [VER-GEN-308](../verification/README.md#ver-gen-308)

## miscellaneous

No standalone miscellaneous test case is recorded. Cross-workflow checks use [TEST-GEN-901](#test-gen-901).
