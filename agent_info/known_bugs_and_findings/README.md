# Known bugs and findings

The 2026-12-10 investigation began with source, documentation, workbook, and provider-contract observations. Each entry records the latest disposition and the scope of the evidence. Earlier expectations and baseline failures are historical where a later decision or correction is recorded.

The user confirmed that live Clarity and PurpleAir downloads and the ordinary monthly Qualtrics API workflow work in their setup. Live empty exports and the scheduler's response-availability check remain open. [VER-DNL-307](../verification/README.md#ver-dnl-307) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [BUG-MQL-208](#bug-mql-208)

## general_instruction_and_info

### BUG-GEN-004

**Resolved. Selected records and upload folders reach their readers and writers.** Initial download validation accepted explicit records folder B, but the metadata reader used the environment's folder A and returned sensor `555001` instead of B's `555002`. Metadata and reference readers now take the explicit folder, with `RECORDS_ROOT_FOLDER` as the fallback. Download, analysis, and report callers forward it. The original example returned B's sensor after correction. Eight cases with 44 assertions and eight isolated mutations covered the records path.

A second probe used upload folder B for a weekly update log while the generated question used A's sensor. The approved follow-up routes creation, distribution, and template updates through a single upload root. The weekly updater accepts the existing `log_root_folder` as the default for `upload_root_folder`. The separate records root selects the source workbook. Report and archive paths use the selected upload root. [VER-GEN-004](../verification/README.md#ver-gen-004) [REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-GEN-104](../requirements/README.md#req-gen-104) · [TEST-GEN-581](../testing/README.md#test-gen-581) · [TEST-WQL-590](../testing/README.md#test-wql-590)

### BUG-GEN-009

**Resolved. Setup preserves existing configuration and collects the SMTP sender.** The original setup overwrote the environment file, discarding skipped and unrelated settings. The SMTP section collected only the API key. Setup now preserves existing settings and comments, confirms each proposed replacement by key, fills missing defaults, and provisions accepted folder paths. When SMTP is selected it collects `SMTP_SENDER` and explains key setup and sender verification. Synthetic setup runs exercised existing, declined, and unrelated values. [VER-GEN-009](../verification/README.md#ver-gen-009) [REQ-GEN-009](../requirements/README.md#req-gen-009) · [REQ-GEN-109](../requirements/README.md#req-gen-109) · [TEST-GEN-681](../testing/README.md#test-gen-681)

### BUG-GEN-015

**Resolved. PurpleAir indexes use one range and the report identifies the calibration estimate.** Metadata and archive consumers originally accepted inconsistent ID lengths. Workbook validation, archive parsing, and report matching now use complete four- to six-digit indexes. The workbook field is `API ID` on `MonitorStatus`. SOP v5 records the rule. An archive for `12345` matches only that index. The calibrated daily PM2.5 statistics identify `pm2.5_alt` as ALT-CF3 and cite the method. The ID regressions and installed report-source checks passed. The separate ALT-CF3 PDF attempt stopped at the local TinyTeX AppData lookup. [VER-GEN-015](../verification/README.md#ver-gen-015) [REQ-GEN-015](../requirements/README.md#req-gen-015) · [REQ-ANL-115](../requirements/README.md#req-anl-115) · [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [TEST-INR-803](../testing/README.md#test-inr-803) · [TEST-ANL-804](../testing/README.md#test-anl-804)

### BUG-GEN-017

**Resolved for R 4.4.2. Package and report functions resolve their dependencies in fresh sessions.** Installed distribution originally stopped before its first request, and clean-session probes exposed archive month and report binding failures. Callers use explicit namespace lookups, including `lubridate::period(months = 1)` for calendar months, and declare the standard namespaces they call. The user selected R 4.4.2 as the package minimum, superseding the manuscript draft's earlier 4.2 statement. Fresh-session probes, report knitting, dependency checks, installation, and the suite passed on 4.4.2 with recorded warnings. [VER-GEN-017](../verification/README.md#ver-gen-017) [REQ-GEN-017](../requirements/README.md#req-gen-017) · [REQ-GEN-117](../requirements/README.md#req-gen-117) · [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [TEST-GEN-846](../testing/README.md#test-gen-846)

### BUG-GEN-018

**Template packaging and README guidance updated.** The baseline installation could not find the repository-relative templates for any of the six report types outside the checkout. The templates are now installed under `inst/report-templates/`. Callers may choose an explicit file or use the matching override in `REPORT_TEMPLATE_FOLDER` and the bundled fallback, in that order. Blank setup input can reset the configured folder, and rendering stages bundled templates in a writable temporary directory. The isolated installation and render checks exercised the six defaults and custom fallback.

The current README covers installation, first use, report paths, the offline suite, and the live sandbox. The original scan recorded placeholder installation text, obsolete generated-site topics, and an absent CI or lockfile. [DOC-GEN-004](../documentation/README.md#doc-gen-004) · [VER-GEN-018](../verification/README.md#ver-gen-018) · [BUG-ANL-022](#bug-anl-022) · [BUG-DNL-025](#bug-dnl-025) · [REQ-GEN-018](../requirements/README.md#req-gen-018) · [TEST-GEN-861](../testing/README.md#test-gen-861) · [TEST-MQL-234](../testing/README.md#test-mql-234)

### BUG-GEN-019

**Resolved offline. Email recipient encoding and submission outcomes.** Both SMTP2GO helpers now send `to` as a flat array of address strings for one or more recipients. An HTTP 200 response with a positive failure count or failure details raises an error with the available counts and details. Weekly and monthly report workflows stop before appending a successful send for partial or complete rejection. Tests intercepted the recipient arrays and provider replies. [VER-GEN-019](../verification/README.md#ver-gen-019) · [BUG-GEN-020](#bug-gen-020) [REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-119](../requirements/README.md#req-gen-119) · [TEST-GEN-881](../testing/README.md#test-gen-881) · [TEST-GEN-883](../testing/README.md#test-gen-883)

### BUG-GEN-020

**Approved workflow corrections verified offline.** PDF-only weekly and monthly Qualtrics runs originally wrote `SendReport`, blocking a later email run. Both now append the marker only after accepted SMTP2GO submission with a positive success count and no detected processing failure. A successful marker stops a repeat before reading archived inputs. Unconfirmed or rejected email raises an error before logging.

Explicit dates select period-specific inputs and outputs for reporting. A weekly report uses the selected date's calendar month for its snapshot even when the week crosses into another month. A historical monthly run reads the current issue log and roster. Analysis defaults to the current calendar month in its reporting timezone. Downloads and instant reports use the month before their reference date, and historical instant reports still use live provider status. Downloads, report entry points, and response retrieval validate dates. A completed sensor download stops before credentials or monitor metadata are needed. [BUG-WQL-108](#bug-wql-108) · [BUG-WQL-109](#bug-wql-109)

Four workbook readers now read through the last populated row with existing row-2 headings and column boundaries. Real XLSX checks covered data at rows 100, 101, and a lone row at 1101. The user retained a literal `*` as the abnormal-answer flag and selected up to five random archive rows per sensor on each Appendix B render. The investigation recorded locale warnings, with the effect on locale-sensitive report content still unmeasured. [VER-GEN-020](../verification/README.md#ver-gen-020) · [BUG-GEN-004](#bug-gen-004) · [BUG-GEN-019](#bug-gen-019) [REQ-GEN-020](../requirements/README.md#req-gen-020) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [REQ-GEN-220](../requirements/README.md#req-gen-220) · [TEST-MQL-901](../testing/README.md#test-mql-901) · [TEST-GEN-910](../testing/README.md#test-gen-910)

### BUG-GEN-106

**Tracking workbook assertions allowed empty or duplicate results.** The initial test used `all()` for monitor types, which accepts a zero-row result, and checked only membership and length for shortcodes, so `c("A", "A")` satisfied the expectation. Strengthened tests assert exact selected IDs, classifications, cardinality and one occurrence of each expected shortcode. The focused and configured baselines provide the execution history. Tested by [TEST-GEN-003](../testing/README.md#test-gen-003). Related verification [VER-GEN-302](../verification/README.md#ver-gen-302). [Test file](../../tests/testthat/test-Helper_File.R)

Legacy alias `ISSUE-06`.

### BUG-GEN-108

**Attachment assertions shared the production encoder.** The original test used the same Base64 and MIME-type calls as production. It could miss a shared serialization error and left its file until session cleanup. A case-scoped file containing the exact bytes `abc` now checks literal `YWJj` and `text/plain`. Tested by [TEST-GEN-014](../testing/README.md#test-gen-014). Related verification [VER-GEN-302](../verification/README.md#ver-gen-302). [Test file](../../tests/testthat/test-Helper_Email.R)

Legacy alias `ISSUE-08`.

### BUG-GEN-109

**Resolved offline. Qualtrics send logs record the attached PDF basename.** The April baseline attached `DataQAReport - 2026-04-01.pdf` and `WeeklyCommunitySensorReport - 2026-04-12.pdf` and logged different hard-coded names. Both generators now record the attachment basename in `SendReport` after confirmed SMTP2GO acceptance. [VER-GEN-306](../verification/README.md#ver-gen-306) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [TEST-MQL-901](../testing/README.md#test-mql-901)

### BUG-GEN-110

**Resolved. The PDF reference manual failed on Unicode box-drawing characters.** The full Windows package check reported a warning on the first manual build and an error on the retry without an index. The LaTeX log identified `U+2500`, `U+2502`, `U+2514`, and `U+251C` in the help pages' directory trees. The roxygen source now uses ASCII trees, and roxygen2 regenerated the four affected topics. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310) · [Clarity archive help](../../man/load_data_from_month_clarity.Rd) · [PurpleAir archive help](../../man/load_data_from_month_purpleAir.Rd) · [Clarity save help](../../man/save_clarity_to_csv.Rd) · [PurpleAir save help](../../man/save_purpleAir_to_csv.Rd)

### BUG-GEN-111

**Resolved. Five document paths triggered the filename portability warning.** The source package previously contained the minimum R version note and four versioned SOPs with filenames flagged by `R CMD check`. The package build now excludes `human_doc/`. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310) · [INFO-GEN-004](<../other information/README.md#info-gen-004>)

- `human_doc/CoAirSensor minimum R version.txt`
- `human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v3 Full Automation .docx`
- `human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v4 Full Automation.docx`
- `human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v5 Full Automation.docx`
- `human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v6 Full Automation.docx`

### BUG-GEN-112

**Resolved. `archive_file_frequency()` lacked package help.** The package exports the helper through `exportPattern(".*")`. The roxygen source now documents the accepted paths, filename conventions, and result, and roxygen2 generated its installed help topic. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310) · [Help topic](../../man/archive_file_frequency.Rd)

### BUG-GEN-113

**Resolved. The package archive included hidden files.** The build now excludes `.lintr.R`. The eight empty `.keep` files under `inst/extdata/CSV` were removed, and `setup_folder_and_file_structure()` creates all eight directories under the user's upload root. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310)

### BUG-GEN-114

**Resolved. The package check reported an invalid license stub.** With `MIT + file LICENSE`, R expects a DCF stub. `LICENSE` now records the original year and holder, and `LICENSE.md` preserves the full text in the repository. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310) · [LICENSE](../../LICENSE) · [LICENSE.md](../../LICENSE.md)

### BUG-GEN-115

**Resolved. The dependency check flagged 13 declared imports.** The audit found no executable package use of `data.table`, `DT`, `formattable`, `geometry`, `ggExtra`, `ggforce`, `ggthemes`, `here`, `kableExtra`, `mailR`, or `shiny`. The bundled Qualtrics templates call `officer::fp_border()`, so `officer` remains a direct import. `rmarkdown` supplies `tinytex` for PDF rendering. The 11 unused packages and the duplicate `tinytex` declaration were removed from `Imports`. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310) · [DESCRIPTION](../../DESCRIPTION)

### BUG-GEN-116

**Resolved. Static analysis reported names supplied by data masks and pipes.** The namespace imports `.data`, `.env`, and `:=` from `rlang`. A package-level declaration identifies the pipe placeholder and the audited column names, including `OriginDate`, `Action`, `timestamp`, and `Tracking Summary`. [VER-GEN-309](../verification/README.md#ver-gen-309) · [VER-GEN-310](../verification/README.md#ver-gen-310) · [Column declarations](../../R/globals.R)

### BUG-GEN-117

**Fixed. Request assertions depended on a loopback web server.** A check with only declared dependencies failed 13 cases because `httr2::req_dry_run()` requires `httpuv` and opens a local socket. Tests now inspect the mocked request, serialize JSON with its configured options and read a QSF upload while the file is still available. This preserves shape, media type, content, and cleanup checks. [httr2 dry run documentation](https://httr2.r-lib.org/reference/req_dry_run.html) · [REQ-GEN-320](../requirements/README.md#req-gen-320) · [VER-GEN-311](../verification/README.md#ver-gen-311)

### BUG-GEN-118

**Fixed. Parsing local midnight could fail or select the wrong instant.** The report window failed on Windows when Kathmandu skipped the first midnight of January 1986. R documents system-dependent resolution of repeated wall times. Month boundaries now use the first valid instant when midnight is absent and the earlier instant when it repeats. [R date-time conversions](https://stat.ethz.ch/R-manual/R-devel/library/base/html/as.POSIXlt.html) · [REQ-GEN-301](../requirements/README.md#req-gen-301) · [TEST-GEN-911](../testing/README.md#test-gen-911) · [TEST-GEN-912](../testing/README.md#test-gen-912) · [VER-GEN-311](../verification/README.md#ver-gen-311)

### BUG-GEN-119

**Fixed. Optional PDF checks could pick an unprobed TeX installation.** Both installed render tests reached the user's TinyTeX installation on Windows after probing a different engine on `PATH`. The shared test helper scopes the TeX Live path to the probed toolchain where applicable and disables downloading LaTeX packages. The two render cases use the same prerequisite checks and skip on CRAN. [TinyTeX reference](https://cran.r-project.org/web/packages/tinytex/refman/tinytex.html) · [REQ-GEN-320](../requirements/README.md#req-gen-320) · [VER-GEN-311](../verification/README.md#ver-gen-311)

### BUG-GEN-120

**Fixed. Standard R namespaces were modified during tests.** Clock tests now mock package-local functions. Prompt and file-failure tests stub copies of the functions under test, and the isolated weekly retrieval test writes to a scratch folder. [CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html) · [Testthat mocking guidance](https://testthat.r-lib.org/reference/local_mocked_bindings.html) · [REQ-GEN-320](../requirements/README.md#req-gen-320) · [VER-GEN-311](../verification/README.md#ver-gen-311)

### BUG-GEN-121

**Fixed. Rerunning setup could erase the tracking workbook.** With the same accepted records path, setup replaced a populated `CAMNMonitorTracking.xlsx` with a blank template. The setup entry points now preserve the existing file and initialize all three sheets together when the file is missing. An exclusive copy protects a workbook created by another setup while the new template is staged. [REQ-GEN-321](../requirements/README.md#req-gen-321) · [TEST-GEN-682](../testing/README.md#test-gen-682) · [VER-GEN-312](../verification/README.md#ver-gen-312)

### BUG-GEN-122

**Fixed. Local test configuration entered source tarballs.** Harmless files at `.RTestEnviron` and `inst/extdata/.RExtEnvTest` passed the old build rules despite being ignored by Git. The build now explicitly excludes both paths. [REQ-GEN-322](../requirements/README.md#req-gen-322) · [VER-GEN-312](../verification/README.md#ver-gen-312) · [Build exclusions](../../.Rbuildignore)

### BUG-GEN-123

**Fixed in the release files. Bundled examples contained personnel information.** The tracking workbook and personnel roster now use synthetic names and addresses. The workbook email links and personal author metadata were removed. Public sensor and reference data, site identifiers, and roster roles were preserved. [REQ-GEN-323](../requirements/README.md#req-gen-323) · [VER-GEN-312](../verification/README.md#ver-gen-312)

### BUG-GEN-124

**Fixed. Developer scripts triggered a package structure note.** The source tarball included the top-level `packageHelperCode/` directory. The build excludes it now. Run the demo and development sandbox from a repository checkout. [Build exclusions](../../.Rbuildignore) · [VER-GEN-313](../verification/README.md#ver-gen-313)

### BUG-GEN-125

**Fixed. The PDF reference manual could truncate a Qualtrics example.** The `create_display_logic_qualtrics()` example exceeded the Rd line-width limit. The roxygen example and generated help now use a wrapped call. [Example source](../../R/Qualtrics_Helper_LogicAndFlow.R) · [Help topic](../../man/create_display_logic_qualtrics.Rd) · [VER-GEN-313](../verification/README.md#ver-gen-313)

### BUG-GEN-126

**Fixed. The patch-level R minimum triggered a CRAN warning.** The user approved R 4.4.0 after compatibility verification. Package metadata, installation guidance, and the minimum-version CI job now use R 4.4.0. The workflow uses the default severity for R dependency checks. [REQ-GEN-117](../requirements/README.md#req-gen-117) · [VER-GEN-313](../verification/README.md#ver-gen-313)

## download

### BUG-DNL-003

**Resolved under the current incomplete-download confirmation policy.** The original PurpleAir downloader marked the month `COMPLETED` even when a failed daily or hourly request produced an error CSV. The December 10 correction kept partial and error CSVs and withheld completion. Five focused cases, the 16-export recorded fixture, and four isolated mutations verified that historical rule.

The later decision applies to both providers. Finish all requests and identify failed IDs and frequencies. For incomplete requests, `Y` or `AUTO_ACCEPT` saves available results and records `COMPLETED`, including when every request failed. `N`, `AUTO_REJECT`, or unattended `MANUAL` leaves existing archives and log rows intact, allowing a retry. Complete runs save and log in all modes. PurpleAir empty histories still count as failed requests. [VER-DNL-003](../verification/README.md#ver-dnl-003) · [BUG-DNL-023](#bug-dnl-023) [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-DNL-103](../requirements/README.md#req-dnl-103) · [DOC-DNL-001](../documentation/README.md#doc-dnl-001) · [TEST-DNL-564](../testing/README.md#test-dnl-564) · [TEST-DNL-566](../testing/README.md#test-dnl-566) · [TEST-DNL-567](../testing/README.md#test-dnl-567)

### BUG-DNL-007

**Resolved. Clarity historical downloads follow the first-file policy and report failures.** The user confirmed use of the first URL even when the server supplies more files. The two retrieval helpers print the polling guide and warn when URLs are omitted from processing. The polling and download paths now raise contextual errors for invalid status responses, provider failure, missing IDs or URLs, exhaustion after 50 checks, and download errors. The monthly caller applies the approved incomplete-download confirmation rule to failed requests. The user reported successful live downloads. Evidence for multiple URLs and failure paths comes from synthetic responses and an isolated completion log. [VER-DNL-007](../verification/README.md#ver-dnl-007) · [VER-DNL-307](../verification/README.md#ver-dnl-307) · [BUG-DNL-003](#bug-dnl-003) · [REQ-DNL-007](../requirements/README.md#req-dnl-007) · [TEST-DNL-641](../testing/README.md#test-dnl-641) · [TEST-DNL-647](../testing/README.md#test-dnl-647)

### BUG-DNL-016

**Resolved. Download tests run without unused private configuration.** Both downloader test files tried to read an ignored `.RExtEnvTest` file before their offline assertions, even though dummy credentials and request fixtures were already supplied. The user approved removing the unused reads. The tracked-only full suite moved from exactly two `read.dcf` setup errors to exit 0 with its existing warnings. Earlier correction reports that show those errors describe historical runs. [VER-DNL-016](../verification/README.md#ver-dnl-016) [REQ-DNL-016](../requirements/README.md#req-dnl-016) · [TEST-DNL-821](../testing/README.md#test-dnl-821) · [TEST-DNL-822](../testing/README.md#test-dnl-822)

### BUG-DNL-023

**Resolved. Existing PurpleAir log rows no longer block the completion check.** Before the retry correction, five original-source cases stopped at the unavailable `dplyr::nrow()` binding. Replacing that call with base `nrow()` let the prior-log, completion and retry checks exercise the intended path. This was a separate prerequisite for the incomplete-month correction. [VER-DNL-023](../verification/README.md#ver-dnl-023) · [BUG-DNL-003](#bug-dnl-003) [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [TEST-DNL-564](../testing/README.md#test-dnl-564)

### BUG-DNL-024

**Resolved. Clarity rejects reference exports that lack datasource IDs.** The direct reference writer raised a `slice()` error with `NULL` and produced blank or `NA` filename IDs with some other invalid inputs. The user approved checking for a nonempty report and a usable `datasourceId` on each row. The direct writer and historical retrieval now share that validation. Unattended offline replays with header-only or unidentified rows left the archive and completion log intact. A report with valid identified rows can still complete when a tracked sensor has no readings. It archives the available observations, leaves measurement QA/QC downstream, and writes an error CSV for that sensor. [VER-DNL-024](../verification/README.md#ver-dnl-024) [BUG-DNL-103](#bug-dnl-103) · [REQ-DNL-318](../requirements/README.md#req-dnl-318) · [REQ-DNL-405](../requirements/README.md#req-dnl-405) · [TEST-DNL-362](../testing/README.md#test-dnl-362) · [TEST-DNL-363](../testing/README.md#test-dnl-363) · [TEST-DNL-451](../testing/README.md#test-dnl-451) · [TEST-DNL-452](../testing/README.md#test-dnl-452)

### BUG-DNL-025

**Resolved in the download vignette.** The vignette formerly referred to `PURPLEAIRKEY`, while the monthly archive workflow defaults to `PURPLEAPI`. The user confirmed `PURPLEAPI` as the canonical name for the monthly download instructions. [DOC-DNL-002](../documentation/README.md#doc-dnl-002)

### BUG-DNL-101

**UTC timestamp formatting shifted the represented instant. Status fixed.** The original renderer gave `2025-01-15T12:00:00-05:00` for input `2025-01-15T12:00:00Z` and `America/New_York`. Parsing must preserve the instant and produce `2025-01-15T07:00:00-05:00`. The old code handled `Z` as a literal in the display zone. The winter and repeated-hour regressions passed after the approved change. Required by [REQ-DNL-302](../requirements/README.md#req-dnl-302). Tested by [TEST-DNL-321](../testing/README.md#test-dnl-321) and [TEST-DNL-322](../testing/README.md#test-dnl-322). Related finding [BUG-DNL-111](#bug-dnl-111) and verification [VER-DNL-301](../verification/README.md#ver-dnl-301). [Format contract](../../man/format_timestamp.Rd)

Legacy alias `ISSUE-01`.

### BUG-DNL-102

**Month-end downloads generated invalid filename dates. Status fixed.** A March 31, 2024 reference date produced an `NA` start for three writers after calendar subtraction landed on a nonexistent February day. Device files must start with `20240201-20240229` and Clarity reference files with `240201-240229`. Required by [REQ-DNL-305](../requirements/README.md#req-dnl-305). Tested by [TEST-DNL-361](../testing/README.md#test-dnl-361), [TEST-DNL-381](../testing/README.md#test-dnl-381), and [TEST-DNL-442](../testing/README.md#test-dnl-442). Related finding [BUG-DNL-112](#bug-dnl-112) and verification [VER-DNL-301](../verification/README.md#ver-dnl-301). [Reference archive naming contract](../../man/save_clarity_aq_reference_to_csv.Rd)

Legacy alias `ISSUE-02`.

### BUG-DNL-103

**Clarity reference splitting failed with no tracked match. Status fixed for the approved workflow.** A valid sensor row with no matching tracked reference reached a grouping operation with inconsistent lengths. The approved behavior warns and skips unlisted IDs, returns zero reference groups for no matches, and can archive valid tracked sensor rows without a reference CSV. Direct writer input errors are tracked under [BUG-DNL-024](#bug-dnl-024). Required by [REQ-DNL-200](../requirements/README.md#req-dnl-200) and [REQ-DNL-304](../requirements/README.md#req-dnl-304). Tested by [TEST-DNL-006](../testing/README.md#test-dnl-006), [TEST-DNL-951](../testing/README.md#test-dnl-951), and [TEST-DNL-952](../testing/README.md#test-dnl-952). Verification [VER-DNL-305](../verification/README.md#ver-dnl-305). [Splitter contract](../../man/split_clarity_reference_data_by_datasource.Rd)

Legacy alias `ISSUE-03`.

### BUG-DNL-104

**Resolved. Clarity requested the last second as an exclusive end.** The old April 2026 payload used April 30 at `23:59:59.000Z`. The API includes the start and excludes the end, so the full April window ends at May 1 at `00:00:00Z`. The outgoing body and polling metadata in both frequency replays reflect the corrected boundary. The user confirmed that live downloads work. The exact boundary regression remains supported by the request captures and provider contract. [REQ-DNL-403](../requirements/README.md#req-dnl-403) · [TEST-DNL-001](../testing/README.md#test-dnl-001) · [TEST-DNL-104](../testing/README.md#test-dnl-104) · [TEST-DNL-441](../testing/README.md#test-dnl-441) · [BUG-DNL-112](#bug-dnl-112) · [VER-DNL-301](../verification/README.md#ver-dnl-301) · [VER-DNL-307](../verification/README.md#ver-dnl-307) · [Clarity request contract](https://api-docs.clarity.io/v2/measurements/report-request.html#common-parameters)

Legacy alias `ISSUE-04`.

### BUG-DNL-107

**The missing-key test depended on caller state. Status fixed in the test suite.** The missing-key branch inherited startup values. Dummy configured keys made both entry points reach folder validation, and a live clock could make the completed period collide with the failed one. Scope explicit empty values and fix the date to preserve distinct log periods. Required by [REQ-DNL-410](../requirements/README.md#req-dnl-410). Tested by [TEST-DNL-101](../testing/README.md#test-dnl-101) and [TEST-DNL-906](../testing/README.md#test-dnl-906). Related verification [VER-GEN-302](../verification/README.md#ver-gen-302). [Date test](../../tests/testthat/test-Workflow_Dates.R)

Legacy alias `ISSUE-07`.

### BUG-DNL-109

**Replayed downloads shared setup and asserted file shape. Status strengthened for the covered workflows.** File-scope setup let cases share mock paths and artifacts, and counts, names and columns could pass after device values were misplaced or lost. Case-scoped setup now checks IDs, frequencies and values against provider fixtures. Tested by [TEST-DNL-101](../testing/README.md#test-dnl-101), [TEST-DNL-102](../testing/README.md#test-dnl-102), and [TEST-DNL-103](../testing/README.md#test-dnl-103). Related verification [VER-GEN-302](../verification/README.md#ver-gen-302). [Clarity replay](../../tests/testthat/test-Download_Clarity.R) [PurpleAir replay](../../tests/testthat/test-Download_PurpleAir.R)

Legacy alias `ISSUE-09`.

### BUG-DNL-111

**The offset-shape assertion could miss an incorrect observation time. Status fixed in the test suite.** Both `12:00:00-05:00` and `07:00:00-05:00` match the same broad pattern, even though they represent different instants. The strengthened assertions check the exact local clock and UTC instant. Tested by [TEST-DNL-002](../testing/README.md#test-dnl-002), [TEST-DNL-321](../testing/README.md#test-dnl-321), and [TEST-DNL-322](../testing/README.md#test-dnl-322). Related finding [BUG-DNL-101](#bug-dnl-101) and verification [VER-DNL-301](../verification/README.md#ver-dnl-301). [Timestamp tests](../../tests/testthat/test-Helper_Time.R)

Legacy alias `ISSUE-11`.

### BUG-DNL-112

**Archive replay omitted month end and unmatched reference inputs. Status strengthened for the approved cases.** Early-May replays of April did not expose a late-month invalid start, the provider's exclusive end, or empty reference membership. Focused tests cover those cases independently. Tested by [TEST-DNL-006](../testing/README.md#test-dnl-006), [TEST-DNL-008](../testing/README.md#test-dnl-008), [TEST-DNL-104](../testing/README.md#test-dnl-104), [TEST-DNL-361](../testing/README.md#test-dnl-361), [TEST-DNL-381](../testing/README.md#test-dnl-381), [TEST-DNL-441](../testing/README.md#test-dnl-441), [TEST-DNL-442](../testing/README.md#test-dnl-442), and [TEST-DNL-952](../testing/README.md#test-dnl-952). Related findings [BUG-DNL-102](#bug-dnl-102), [BUG-DNL-103](#bug-dnl-103), and [BUG-DNL-104](#bug-dnl-104). Verification [VER-DNL-301](../verification/README.md#ver-dnl-301) and [VER-DNL-305](../verification/README.md#ver-dnl-305). [Clarity replay](../../tests/testthat/test-Download_Clarity.R) [PurpleAir replay](../../tests/testthat/test-Download_PurpleAir.R)

Legacy alias `ISSUE-12`.

### BUG-DNL-113

**PurpleAir status requests rejected more than one sensor ID. Status fixed.** httr2 rejected a documented numeric or character vector before the request reached HTTP. The approved query sends one comma-separated `show_only` value. The status replay checks reading association when the provider returns rows in a different order and the wire-format regression checks both vector types and the instant caller's prejoined string. Required by [REQ-DNL-307](../requirements/README.md#req-dnl-307). Tested by [TEST-DNL-371](../testing/README.md#test-dnl-371) and [TEST-DNL-372](../testing/README.md#test-dnl-372). Related verification [VER-DNL-302](../verification/README.md#ver-dnl-302). [Helper contract](../../man/get_multi_sensors_status.Rd) [Query reference](https://mazamascience.github.io/AirSensor2/reference/PurpleAir_getSensorsData.html)

Legacy alias `ISSUE-13`.

### BUG-DNL-114

**Resolved offline. Archive filenames determine the averaging period.** The baseline returned daily-only CSVs as both daily and hourly after the upload folder was renamed `Hourly-Archives`. The defect reached both Instant Report archive readers and the monthly analysis paths for Clarity, Clarity reference stations, and PurpleAir. A shared filename classifier now uses the archive frequency field and recognizes the tested legacy layouts. The rename regression returned each daily CSV only in the daily results. [VER-GEN-306](../verification/README.md#ver-gen-306) · [VER-DNL-308](../verification/README.md#ver-dnl-308) · [REQ-DNL-305](../requirements/README.md#req-dnl-305)

## monthly_qualtrics

### BUG-MQL-001

**Resolved for canonical workbook headers.** Three Qualtrics readers previously looked for inconsistent capitalization in headings supplied by workbook setup and snapshots. The approved headings are `Data Sharing Setting`, `Location Short Code`, `Short Code`, and `Host Contact Person`. Five references across the monitor, site and personnel readers now use these names, with no legacy aliases. Three XLSX regressions passed, all five heading reversions were detected, and the isolated build passed. [VER-MQL-001](../verification/README.md#ver-mql-001) [REQ-MQL-001](../requirements/README.md#req-mql-001) · [TEST-MQL-521](../testing/README.md#test-mql-521) · [TEST-MQL-522](../testing/README.md#test-mql-522) · [TEST-MQL-523](../testing/README.md#test-mql-523)

### BUG-MQL-002

**Resolved for issue accumulation.** In `concentrate_unresolved_monitor_qualtrics()`, any empty tracking, maintenance, or data follow-up category for either provider used to return `NULL`, discarding the accumulator. An empty category now preserves the carried-forward list, while nonempty categories append their issues. Five regression cases preserved the expected schema and prior entries, and both deliberate defects were detected. Resolution and tracker filtering follow the separate user decision. [VER-MQL-002](../verification/README.md#ver-mql-002) · [BUG-MQL-204](#bug-mql-204) [REQ-MQL-002](../requirements/README.md#req-mql-002) · [TEST-MQL-541](../testing/README.md#test-mql-541) · [TEST-MQL-230](../testing/README.md#test-mql-230)

### BUG-MQL-008

**Resolved. Survey distribution follows the selected datacenter.** A hard-coded USF distribution URL ignored the override. The monthly and weekly senders and weekly reminder now use one `base_url` for mailing-list creation, contact addition, and distribution. USF is the default. The weekly reminder's log lookup was corrected to select the relevant response rows. The user confirmed the live monthly workflow in their setup. Offline request captures show how explicit overrides and weekly calls are routed. [VER-MQL-008](../verification/README.md#ver-mql-008) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [BUG-MQL-203](#bug-mql-203) · [REQ-MQL-008](../requirements/README.md#req-mql-008) · [TEST-MQL-661](../testing/README.md#test-mql-661) · [TEST-WQL-665](../testing/README.md#test-wql-665)

### BUG-MQL-201

**Resolved at the file readers. Monthly report inputs enforce a single analyst.** The source review found a possible multi-value report input after retrieval kept one response per recipient. The sender and collector now report the count and file path when `MainPersonnel.csv` has two or more `Analyst` rows. The saved-response reader likewise rejects more than one distinct nonblank `RecipientEmail`. Synthetic file regressions and mutations covered both checks. [VER-MQL-201](../verification/README.md#ver-mql-201) [REQ-MQL-204](../requirements/README.md#req-mql-204) · [TEST-MQL-256](../testing/README.md#test-mql-256) · [TEST-MQL-257](../testing/README.md#test-mql-257)

### BUG-MQL-202

**Resolved. Creation completion follows confirmed publication.** The original `CreateSurvey` marker was written immediately after import, so failed activation or publication could suppress a retry and let distribution proceed. The workflow now records an imported ID in a per-month pending file under `CSV/Exports`. A retry reuses that ID. The completion marker is appended and the pending file removed after the version response identifies the survey and reports `published = true`. The user confirmed the ordinary live monthly workflow. The synthetic failure and pending-ID retry passed. The creation integration case also passed in the later full offline run. [VER-MQL-202](../verification/README.md#ver-mql-202) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [VER-GEN-305](../verification/README.md#ver-gen-305) · [BUG-MQL-207](#bug-mql-207) · [REQ-MQL-202](../requirements/README.md#req-mql-202) · [TEST-MQL-261](../testing/README.md#test-mql-261) · [TEST-MQL-223](../testing/README.md#test-mql-223)

### BUG-MQL-203

**Resolved. Template question requests use one datacenter.** Question GET originally defaulted to USF while POST and PUT defaulted to IAD. The three now default to `https://usf.az1.qualtrics.com`. Monthly and weekly template updaters pass the selected `base_url` to the matrix helper. The monthly updater passes it to both unresolved-question updates as well. The user confirmed the live monthly workflow in their setup. Default-host assertions and alternate-host routing are covered by offline request captures. [VER-MQL-203](../verification/README.md#ver-mql-203) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [BUG-MQL-008](#bug-mql-008) · [REQ-MQL-210](../requirements/README.md#req-mql-210) · [TEST-MQL-266](../testing/README.md#test-mql-266) · [TEST-MQL-269](../testing/README.md#test-mql-269)

### BUG-MQL-204

**Closed as acceptable issue-log behavior.** `UnresolvedMonitor.csv` can retain rows marked `Yes`. The next survey offers only open rows. In the May probe, the analyst resolved March's `HealthFail` for sensor `1234` and left April's occurrence open. The May PDF rendered, the written tracker retained both rows, and both June question payloads contained April alone. The original assertion required deleting March. The user approved retaining it, consistent with the CSV's role as an issue log. The revised acceptance case passed in the full offline run. [VER-MQL-204](../verification/README.md#ver-mql-204) · [VER-GEN-305](../verification/README.md#ver-gen-305) · [BUG-MQL-002](#bug-mql-002) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [TEST-MQL-244](../testing/README.md#test-mql-244)

### BUG-MQL-205

**Closed with a help correction.** The monthly snapshot helper's former help said its return was `NULL`. The write probe observed a copy at the expected path with `value = TRUE` and `visible = FALSE`. The user chose to document the existing `invisible(TRUE)` success value. The monthly template updater uses the copy as a workflow step. [VER-MQL-205](../verification/README.md#ver-mql-205)

### BUG-MQL-206

**Resolved for the live monthly workflow reported by the user.** A baseline check captured a full QSF sent as JSON to `/API/v3/survey-definitions`. The schema mock returned HTTP 400. Monthly and weekly creation now share a helper that uses multipart `POST /API/v3/surveys`, reads `result.id`, and removes its temporary file. The user confirmed the normal monthly API workflow in their account. Recorded checks of QSF contents, the source template and activation and publication targeting come from offline tests. Weekly creation has its own workflow scope. [VER-MQL-206](../verification/README.md#ver-mql-206) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [REQ-MQL-202](../requirements/README.md#req-mql-202) · [TEST-MQL-201](../testing/README.md#test-mql-201) · [TEST-MQL-223](../testing/README.md#test-mql-223)

### BUG-MQL-207

**Resolved in unit scope. Template update precedes a new monthly import.** Creation now requires at least one successful `UpdateMonthlyTemplate` entry in `QualtricsUpdateLog.csv` in the selected upload root for the selected calendar month and year. For a May survey, either May 2 or May 17 can qualify. An April update, a May update in another year, or a weekly action cannot satisfy the gate. The check runs before the first Qualtrics call for a new import. Pending imports can finish using their saved ID. [VER-MQL-207](../verification/README.md#ver-mql-207) · [BUG-MQL-202](#bug-mql-202) [REQ-MQL-209](../requirements/README.md#req-mql-209) · [TEST-MQL-286](../testing/README.md#test-mql-286) · [TEST-MQL-223](../testing/README.md#test-mql-223)

### BUG-MQL-208

**Monthly guard resolved offline and normal live retrieval confirmed by the user.** A zero-row export could replace saved inputs with an unusable export. The monthly retriever now errors immediately after a zero-row fetch, identifying the month and survey and preserving both saved CSVs and their retrieval markers. A later one-row result saved normally in the unit check. A separate workflow replay checked preservation when the client throws. The live client's behavior before any response is available and the scheduler's response-availability check remain open. The equivalent weekly case is queued. [VER-MQL-208](../verification/README.md#ver-mql-208) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [REQ-MQL-404](../requirements/README.md#req-mql-404) · [REQ-MQL-209](../requirements/README.md#req-mql-209) · [TEST-MQL-227](../testing/README.md#test-mql-227) · [TEST-MQL-291](../testing/README.md#test-mql-291) · [TEST-WQL-110](../testing/README.md#test-wql-110)

### BUG-MQL-209

**Resolved for the live monthly distribution reported by the user.** The recorded provider prose and example listed different combinations of list, directory and contact identifiers. The package sends `recipients.mailingListId`, and the user confirmed the monthly API workflow works in their setup. The exact submitted fields are covered by the offline request capture. The finding records compatibility for the confirmed monthly setup. [VER-MQL-209](../verification/README.md#ver-mql-209) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [REQ-MQL-203](../requirements/README.md#req-mql-203) · [TEST-MQL-224](../testing/README.md#test-mql-224)

### BUG-MQL-210

**Closed by user decision. The retrieval schedule defines the deadline.** The analyst uses a Multiple link, which can continue accepting submissions after the scheduled retrieval deadline. Retrieval keeps the latest available submission, identified using `RecipientEmail`. Later submissions affect saved report inputs only if someone intervenes manually. Offline replays checked the requested link type and latest-response selection. The schedule itself is user-confirmed. [VER-MQL-210](../verification/README.md#ver-mql-210) [REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-MQL-404](../requirements/README.md#req-mql-404) · [TEST-MQL-224](../testing/README.md#test-mql-224) · [TEST-MQL-226](../testing/README.md#test-mql-226)

### BUG-MQL-211

**Closed with operator documentation. Mixed question descriptions can emit three parser warnings.** The monitor pass expects a three-field `sub` such as `555901, PurpleAir, April site`. The unresolved-issue pass expects four, such as `2026-03-01, 555901, April site, HealthFail`. Both passes see metadata without a `sub`. The user retained parser behavior and approved documenting the relationship between internal question IDs, exported tags, columns, and these warnings. Real monthly PDFs and offline report-data checks retained expected device data, notes and issue dispositions despite the warnings. [VER-MQL-211](../verification/README.md#ver-mql-211) [DOC-MQL-001](../documentation/README.md#doc-mql-001) · [TEST-MQL-228](../testing/README.md#test-mql-228) · [TEST-MQL-230](../testing/README.md#test-mql-230) · [TEST-MQL-234](../testing/README.md#test-mql-234) · [TEST-MQL-243](../testing/README.md#test-mql-243) · [TEST-MQL-244](../testing/README.md#test-mql-244)

### BUG-MQL-212

**Resolved. The May invitation acceptance test checks the approved send-log fields.** The initial run passed the invitation checks and failed an unsupported assertion that the distribution ID populated `SaveData`. The updated test checks the dated `SendSurvey` action after acceptance and preservation of earlier rows. The nine-assertion offline replay passed. [REQ-MQL-203](../requirements/README.md#req-mql-203) · [TEST-MQL-241](../testing/README.md#test-mql-241)

### BUG-MQL-110

**The distribution calculation produced a missing month-end expiry. Corrected and unit-verified.** Adding a calendar month to January 31 produced a missing date. Calculating in the caller's local time could also select the wrong UTC date. The shared helper now uses the UTC calendar and rolls back to the next month's last day when needed. The monthly Multiple Completes workflow places its operational cutoff in the retrieval schedule. [REQ-WQL-322](../requirements/README.md#req-wql-322) · [TEST-MQL-015](../testing/README.md#test-mql-015) · [VER-WQL-312](../verification/README.md#ver-wql-312) · [BUG-MQL-210](#bug-mql-210) · [Distribution contract](../../man/distribute_qualtrics_survey.Rd)

Legacy alias `ISSUE-10`.

### BUG-MQL-213

**Resolved. Monthly QA report cells clipped text and left excessive space around it.** In the December 2026 PDF, the Clarity health table on pages 6 and 7 had right-shifted text inside cells, clipped IDs and short codes, and a humidity heading that reached 590 points on a Letter page with a 569-point right margin. The monthly template combined 20-point padding with widths that could grow after the initial page fit. It now uses three-point padding and thinner rules, and reserves the identifier widths before distributing the available space. The synthetic PDF replay confirmed clearance at the cell dividers and within the page margin. [REQ-MQL-405](../requirements/README.md#req-mql-405) · [TEST-MQL-991](../testing/README.md#test-mql-991) · [DOC-MQL-004](../documentation/README.md#doc-mql-004) · [VER-MQL-335](../verification/README.md#ver-mql-335)

### BUG-MQL-214

**Monthly retrieval changed session credentials through client setup. Corrected and verified offline.** The original workflow passed its key argument and the fixed USF host to `qualtRics::qualtrics_api_credentials(install = FALSE)` before fetching. An isolated call in qualtRics 3.3.0 changed the synthetic caller key and host to the supplied values. Monthly retrieval now uses the caller's configured session. The updated retrieval integration cases passed in the unfiltered offline run. [REQ-MQL-406](../requirements/README.md#req-mql-406) · [TEST-MQL-992](../testing/README.md#test-mql-992) · [VER-MQL-337](../verification/README.md#ver-mql-337) · [VER-GEN-305](../verification/README.md#ver-gen-305) · [BUG-WQL-105](#bug-wql-105)

### BUG-MQL-215

**Resolved offline. Monthly reports retain unanswered issues and record each new occurrence once.** In the baseline, a missing follow-up answer set an open issue's `Resolved` value to `NA`, dropping it from the next survey and eventually from the tracker. Rerendering also duplicated a starred issue. Current-month reports apply explicit `Yes` or `No` decisions to the full tracker and key insertions by origin date, device ID, and reason. Two May renders preserve the same tracker contents, including the unanswered row and earlier resolved rows. June offers only the three open occurrences. [VER-GEN-306](../verification/README.md#ver-gen-306) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [TEST-MQL-244](../testing/README.md#test-mql-244)

## weekly_qualtrics

Shared findings cover the upload root, distribution and template question routing, QSF import, and report submission. [BUG-GEN-004](#bug-gen-004) · [BUG-GEN-019](#bug-gen-019) · [BUG-GEN-020](#bug-gen-020) · [BUG-MQL-008](#bug-mql-008) · [BUG-MQL-203](#bug-mql-203) · [BUG-MQL-206](#bug-mql-206)

### BUG-WQL-105

**Weekly response retrieval changed session credentials and host. Corrected and unit-verified.** The original implementation set `QUALTRICS_API_KEY` and `QUALTRICS_BASE_URL` before fetching. A default call overrode the host. An explicit call overrode both settings, and they persisted after success or error. Weekly retrieval now uses the caller's configured session. The obsolete credential arguments were removed after checking repository callers. [REQ-WQL-409](../requirements/README.md#req-wql-409) · [TEST-WQL-666](../testing/README.md#test-wql-666) · [VER-WQL-302](../verification/README.md#ver-wql-302) · [Retrieval contract](../../man/qualtrics_retrieve_weekly_response.Rd)

Legacy alias `ISSUE-05`.

### BUG-WQL-106

**A zero-row weekly re-fetch replaced saved report inputs. Corrected and verified offline.** In the original week-of-March-29 replay, the workflow returned normally, removed the saved `R_saved` response from its CSV, replaced the saved question text, and appended `RetrieveResponse` and `RetrieveQuestionDesc` entries. Retrieval now rejects zero rows immediately after fetching and preserves both CSVs and the log. The valid retry refreshed both files and appended the two retrieval pointers. [REQ-WQL-411](../requirements/README.md#req-wql-411) · [TEST-WQL-111](../testing/README.md#test-wql-111) · [VER-WQL-304](../verification/README.md#ver-wql-304) · [Retrieval code](../../R/Qualtrics_Weekly_RetrieveSurvey.R)

### BUG-WQL-107

**Weekly creation recorded completion before publication. Corrected and verified offline.** The original replay logged `CreateSurvey` before publication returned HTTP 503. The sender trusted the entry and attempted to create a mailing list. Weekly creation now saves the imported ID for retry and logs `CreateSurvey` after Qualtrics confirms publication of that ID. The corrected replay blocked mailing during the failure, retried `SV-week` without reimporting, and logged completion once. [REQ-WQL-412](../requirements/README.md#req-wql-412) · [TEST-WQL-667](../testing/README.md#test-wql-667) · [VER-WQL-308](../verification/README.md#ver-wql-308) · [Weekly creation](../../R/Qualtrics_Weekly_CreateSurvey.R)

### BUG-WQL-108

**Resolved offline. Weekly invitations and reminders use the selected month's roster.** The baseline April 16 calls used the April survey and response log alongside the May host roster. The selected date now reaches both workbook lookups. With distinct April and May hosts, the replay invited both April hosts and reminded only the April host who had yet to respond. [VER-GEN-306](../verification/README.md#ver-gen-306) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [TEST-WQL-670](../testing/README.md#test-wql-670)

### BUG-WQL-109

**Resolved offline. Weekly creation rejects a future date before computing the week.** The June 14 baseline with a May 18 clock reached the mocked Qualtrics requests and wrote a future `CreateSurvey` row. The regression rejects both a future day in the same week and a future week before any request or write. The confirmed-publication retry also passed. [VER-GEN-306](../verification/README.md#ver-gen-306) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [TEST-WQL-667](../testing/README.md#test-wql-667)

## analysis_report

### BUG-ANL-012

**Resolved. Plots and template arguments use the approved averaging-period labels.** PM2.5 plots formerly labeled 35 µg/m³ as an hourly standard. Daily device, daily site, hour-of-day, and day-of-week plots keep the line and identify it as an EPA 24-hour reference with a reference-only caption. The NO2 descriptive table calls label their one-hour inputs as hourly. Plot, template, and rendered placement checks passed. [VER-ANL-012](../verification/README.md#ver-anl-012) · [EPA NAAQS table](https://www.epa.gov/criteria-air-pollutants/naaqs-table) [REQ-ANL-012](../requirements/README.md#req-anl-012) · [TEST-ANL-741](../testing/README.md#test-anl-741) · [TEST-ANL-745](../testing/README.md#test-anl-745)

### BUG-ANL-013

**Resolved for the approved cutoff, plot range, reporting timezone, and reference-series rules.** Tables keep the inclusive maximum of 500. Plot statistics include observations before the display is limited to 0–60. Warnings identify individual readings above the applicable limit with the timestamp, value, device and series where available. A value above 500 appears once in the 500 list. The original example of 10, 20, 30, and 90 now shows a median of 25 and mean of 37.5, with an entry for 90. A synthetic all-above-500 series exposed a secondary empty color-scale failure, now handled with a zero-count summary and missing statistics.

Analysis and both instant reports accept `timezone`, with fixed UTC−05 as the default. A named zone such as `America/New_York` applies local DST. Convert instants before day, hour, or weekday grouping. Recent instant-report requests use UTC instants corresponding to the local month bounds. Downloaded archives and their completeness retain the UTC archive calendar. PM2.5 and NO2 reference monitors contribute calibrated comparison measurements only, even when a raw field happens to exist. Regression and rendering evidence covers these independent behaviors. [VER-ANL-013](../verification/README.md#ver-anl-013) · [BUG-INR-014](#bug-inr-014) [REQ-ANL-013](../requirements/README.md#req-anl-013) · [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-ANL-313](../requirements/README.md#req-anl-313) · [TEST-ANL-761](../testing/README.md#test-anl-761) · [TEST-INR-776](../testing/README.md#test-inr-776) · [TEST-ANL-780](../testing/README.md#test-anl-780)

### BUG-ANL-021

**Resolved. Monthly analysis figures knit cleanly and land in the selected month folder.** Paired plots mapped series to fill while labeling colour, and time-grouped plots supplied a colour label without a corresponding scale. The original templates wrote ggplot2's unknown-label message into knitted output. The original renderer also derived its output destination from the template. The fix placed both reports in a dedicated month folder under the selected upload root and corrected the plot labels. Setup offers to prepare the base folder. Synthetic report replays checked the destination, labels, charts, and out-of-range notes. [VER-ANL-021](../verification/README.md#ver-anl-021) · [BUG-ANL-022](#bug-anl-022) · [BUG-ANL-023](#bug-anl-023) · [REQ-ANL-201](../requirements/README.md#req-anl-201) · [REQ-ANL-202](../requirements/README.md#req-anl-202) · [TEST-ANL-971](../testing/README.md#test-anl-971) · [TEST-ANL-972](../testing/README.md#test-anl-972)

### BUG-ANL-022

**Resolved for the tested Windows render path.** The first PDF probe lost charts where a path combined spaces with a dotted directory. Pandoc interpreted a backslash before the dot as a Markdown escape. The renderer now normalizes Windows figure paths during rendering and restores the caller's knitr hook afterward. Both real PDFs and a custom HTML report retained their charts in the affected layout. [VER-ANL-022](../verification/README.md#ver-anl-022) · [BUG-GEN-018](#bug-gen-018) [REQ-ANL-202](../requirements/README.md#req-anl-202)

### BUG-ANL-023

**Resolved. Monthly analysis reports belong under `CSV`.** The November 2026 NO₂ report went into `Analysis-Report/2026-11/` directly under the upload root. Setup and rendering now use `CSV/Analysis-Report/`, and rendering creates the month subfolder. [REQ-ANL-201](../requirements/README.md#req-anl-201) · [VER-ANL-023](../verification/README.md#ver-anl-023)

### BUG-ANL-024

**Resolved. Combined data help described the wrong sort order.** The `combine_and_sort()` help said the results were ordered by device ID. In a synthetic case `Z900` at `MNR` preceded `A100` at `AAA` in metadata and both sets of readings. The user confirmed that site priorities determine the order. The help now describes that order and the device-ID matching, and a regression checks both. [REQ-ANL-408](../requirements/README.md#req-anl-408) · [TEST-ANL-973](../testing/README.md#test-anl-973) · [VER-ANL-024](../verification/README.md#ver-anl-024)

### BUG-ANL-025

**Resolved. Hourly PurpleAir raw PM2.5 had a 24-hour field name.** The hourly loader copied `pm2.5_atm` into `pm2_5ConcMass24HourMean.raw`. The repository scan found that bundled plots consume the hourly calibrated field and use the 24-hour raw field for daily data. The user approved a direct rename to `pm2_5ConcMass1HourMean.raw` in the hourly output. The loader help now specifies the output names for both frequencies. [REQ-ANL-409](../requirements/README.md#req-anl-409) · [TEST-ANL-974](../testing/README.md#test-anl-974) · [VER-ANL-025](../verification/README.md#ver-anl-025)

## instant_report

### BUG-INR-005

**Resolved in the approved Clarity Celsius scope.** Provider Celsius readings originally reached the helper and graph unchanged, but the default cutoff was 140 and the graph was labeled Fahrenheit. The user selected Celsius and the equivalent strict cutoff above 60 °C. Clarity labels and threshold documentation use Celsius, and data determine the temperature display range. Raw provider readings remain available unchanged. Helper and template regressions and isolated mutations passed, with no full PDF in this correction check. [VER-INR-005](../verification/README.md#ver-inr-005) [REQ-INR-005](../requirements/README.md#req-inr-005) · [TEST-INR-601](../testing/README.md#test-inr-601) · [TEST-INR-604](../testing/README.md#test-inr-604)

### BUG-INR-006

**Resolved. Clarity's raw internal humidity column uses the humidity threshold.** The helper originally fell back to a cutoff of 100 for `relHumidInternal1HourMean.raw`. It now recognizes that column case-insensitively and uses the default 101% RH or the caller's override. The comparison remains strictly greater than the selected cutoff. Synthetic checks covered the default, override, typical humidity columns, and generic fallback. [VER-INR-006](../verification/README.md#ver-inr-006) [REQ-INR-006](../requirements/README.md#req-inr-006) · [TEST-INR-621](../testing/README.md#test-inr-621) · [TEST-INR-623](../testing/README.md#test-inr-623)

### BUG-INR-010

**Resolved. Both templates show the SOP color at exactly 75% completeness.** The original red rule overlapped yellow at 25% missing and won because it was applied last. Missing-only summaries at 75% completeness or above are yellow. Missing-only summaries below 75% and summaries with combined issues are red. Synthetic recent and archived tables for both providers checked the equality boundary and mixed summaries. [VER-INR-010](../verification/README.md#ver-inr-010) [REQ-INR-010](../requirements/README.md#req-inr-010) · [TEST-INR-701](../testing/README.md#test-inr-701) · [TEST-INR-704](../testing/README.md#test-inr-704)

### BUG-INR-011

**Resolved in the SOP.** SOP v3 and the draft differed on trend equality, flat-run duration and the PM2.5 spike unit. The user approved the inclusive threshold of 95% of all readings for trend dominance, the strict threshold of more than 12 elapsed hours for prolonged repeated values, and a PM2.5 spike cutoff above 100 µg/m³. SOP v4 recorded these rules for both providers, including the draft and code's exclusion of humidity from the flat-run check. The hourly-gap correction is tracked separately. [VER-INR-011](../verification/README.md#ver-inr-011) · [BUG-INR-014](#bug-inr-014) [REQ-INR-011](../requirements/README.md#req-inr-011) · [DOC-GEN-001](../documentation/README.md#doc-gen-001)

### BUG-INR-014

**Resolved for archive coverage and hourly continuity.** Duplicate and out-of-month rows previously inflated completeness and could return `Full`. Each expected UTC hour within the month now contributes once per sensor and field when at least one row has a value. Invalid, off-hour, and out-of-month times do not count. Synthetic duplicate cases returned 25% missing after the fix. The recorded April fixture had no ordinary-sensor duplicates. Clarity's recent check now detects a missing last expected hour using the corrected exclusive-month boundary.

Both provider helpers split repeated-value runs when a timestamp gap exceeds one hour. A recorded hourly `NA` may still be part of a run. The default threshold remains strictly more than 12 elapsed hours. The user retained the full-calendar-month completeness denominator for partial-month deployments. [VER-INR-014](../verification/README.md#ver-inr-014) · [BUG-INR-011](#bug-inr-011) · [BUG-ANL-013](#bug-anl-013) [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-114](../requirements/README.md#req-inr-114) · [TEST-INR-781](../testing/README.md#test-inr-781) · [TEST-INR-786](../testing/README.md#test-inr-786) · [TEST-INR-787](../testing/README.md#test-inr-787)

### BUG-INR-015

**Resolved. An unmapped Clarity device made the Device ID column too wide.** The user reported that `A6GWT63H, DeviceID not fetchable` took disproportionate width in the instant PDF's alarm-history table and pushed `Communication` into `Internal Sensors`. Both Clarity status tables sized their columns using the full fallback label. The bundled template now inserts two line breaks before sizing and reduces the Device ID cell's right padding so `not fetchable` fits on one line. The PDF replay confirmed all three lines and restored clearance between the alarm headers. [REQ-INR-318](../requirements/README.md#req-inr-318) · [TEST-INR-804](../testing/README.md#test-inr-804) · [VER-INR-015](../verification/README.md#ver-inr-015)

### BUG-INR-016

**Resolved. The Clarity archive completeness table clipped the Code column.** In the reported PDF, the `Code` and `Time` headings touched and the colored Time cells covered the right side of site codes such as `JWP`. Section 3.1 previously scaled every column and widened ID afterward, leaving Code too narrow and risking a table wider than the printable area. The template now sizes ID and Code first, then scales Time and the measurement columns within the remaining width. The PDF replay confirmed clearance between each site code and the colored Time cells. [REQ-INR-319](../requirements/README.md#req-inr-319) · [TEST-INR-805](../testing/README.md#test-inr-805) · [DOC-INR-003](../documentation/README.md#doc-inr-003) · [VER-INR-016](../verification/README.md#ver-inr-016)

### BUG-INR-017

**Resolved in SOP v6. SOP v5 pointed operators to the wrong Instant Report folder.** Preparation step 3 used `CSV/InstantReport/<Year-month>`. The user confirmed on December 17, 2026 that both reports belong in `CSV/Instant-Report/YYYY-MM` under the upload root. SOP v6 corrects the path and records the correction in its revision history. [REQ-INR-320](../requirements/README.md#req-inr-320) · [VER-INR-017](../verification/README.md#ver-inr-017) · [SOP v6](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v6 Full Automation.docx>)

### BUG-INR-018

**Resolved. PurpleAir Table 3 accepted a CSV missing `sensor_index`.** The shared daily and hourly header list contained only the five measurement fields. The archive reader already dropped files without `time_stamp`. The generator now requires both `time_stamp` and `sensor_index` alongside the measurement fields. In the offline regression, sensor `123456`'s daily header result changed from `Normal` to `Missing`, and all eight assertions passed. The related Clarity finding is tracked in [BUG-INR-019](#bug-inr-019). [REQ-INR-308](../requirements/README.md#req-inr-308) · [TEST-INR-806](../testing/README.md#test-inr-806) · [VER-INR-019](../verification/README.md#ver-inr-019) · [PurpleAir header list](../../R/Report_GeneratePurpleAir.R#L237)

### BUG-INR-019

**Resolved. Clarity Table 3 accepted archives with missing measurement headers.** The daily and hourly checks required only calibrated PM2.5 and NO₂ along with raw temperature and humidity. The workflow regression confirmed that a file missing any of the four other required fields received `Normal`. The generator now requires raw and calibrated PM2.5, NO₂, temperature, and humidity for each frequency. All eight incomplete files received `Missing` after the fix, and the two complete files received `Normal`. This finding was first recorded in [BUG-INR-018](#bug-inr-018). [REQ-INR-308](../requirements/README.md#req-inr-308) · [TEST-INR-807](../testing/README.md#test-inr-807) · [VER-INR-020](../verification/README.md#ver-inr-020) · [Clarity header lists](../../R/Report_GenerateClarity.R#L250)

### BUG-INR-020

**Resolved. Appendix B source comments described ten rows.** The Clarity and PurpleAir templates already used `sample_n(size = min(5, nrow(x)))` for the approved limit of five rows per sensor. The user confirmed both comments should describe the five-row limit. The Clarity integration test verified the existing sampling behavior with distinct archive sizes and two fixed random seeds. [REQ-GEN-220](../requirements/README.md#req-gen-220) · [TEST-INR-808](../testing/README.md#test-inr-808) · [VER-INR-025](../verification/README.md#ver-inr-025) · [Clarity comment](../../inst/report-templates/Report_ClarityTemplate.Rmd#L326) · [PurpleAir comment](../../inst/report-templates/Report_PurpleAirTemplate.Rmd#L271)

### BUG-INR-021

**Resolved. The PurpleAir Appendix B timestamp comment named the wrong column.** The guard checks `time_stamp`, and the table uses that field for its Time column. The user approved correcting the adjacent comment to name `time_stamp`. The sampling test verified that the original archive instants appear in the selected report timezone. [PurpleAir guard](../../inst/report-templates/Report_PurpleAirTemplate.Rmd#L268) · [TEST-INR-809](../testing/README.md#test-inr-809) · [VER-INR-026](../verification/README.md#ver-inr-026)

### BUG-INR-022

**Resolved offline. Header-only Clarity archives remain visible and supply zero readings.** The baseline attempted to extract the ID from the first row of an empty hourly CSV and halted. The reader uses the sensor ID in recognized filenames for empty tables. Table 3 can assess the headers, completeness reports zero observations, and Appendix B shows a message when it has no hourly samples. Months with archive files and no usable measurements raise a specific error. The daily-plus-empty-hourly scenario rendered a PDF. [VER-GEN-306](../verification/README.md#ver-gen-306) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [TEST-INR-807](../testing/README.md#test-inr-807)

## miscellaneous

The open-specification register covers legacy archive handling, malformed provider payloads, retry and concurrent-writer policies, and QA/QC cases beyond the approved benchmarks.
