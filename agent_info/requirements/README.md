# Requirements

See the [ID standard](<../other information/README.md#info-gen-001>). Entries identify the authority for expected behavior. Execution and its limits are recorded under the linked verification IDs. Open entries need a decision before they can be used as test expectations. Earlier intake, decisions, and traceability rows are recoverable through [INFO-GEN-003](<../other information/README.md#info-gen-003>).

## general_instruction_and_info

### REQ-GEN-004

**Records folder precedence. User-approved.** Pass the selected `records_folder` through monitor/reference readers, reference shortcodes and co-location, Clarity splitting, downloads, analyses and instant reports. The explicit folder wins over `RECORDS_ROOT_FOLDER`. Omission uses the environment default. Keep old positional arguments and forward the public report argument `records_root_folder` as `records_folder`. Routing without mutating the process environment is a derived invariant. Explicit `NULL` and empty paths have no new approved behavior. [BUG-GEN-004](../known_bugs_and_findings/README.md#bug-gen-004) · [VER-GEN-004](../verification/README.md#ver-gen-004)

Legacy alias `REQ-F04-001`. Mapped cases [TEST-ANL-109](../testing/README.md#test-anl-109) · [TEST-ANL-585](../testing/README.md#test-anl-585) · [TEST-ANL-586](../testing/README.md#test-anl-586) · [TEST-DNL-006](../testing/README.md#test-dnl-006) · [TEST-DNL-102](../testing/README.md#test-dnl-102) · [TEST-DNL-103](../testing/README.md#test-dnl-103) · [TEST-DNL-583](../testing/README.md#test-dnl-583) · [TEST-DNL-584](../testing/README.md#test-dnl-584) · [TEST-DNL-588](../testing/README.md#test-dnl-588) · [TEST-GEN-003](../testing/README.md#test-gen-003) · [TEST-GEN-581](../testing/README.md#test-gen-581) · [TEST-GEN-582](../testing/README.md#test-gen-582) · [TEST-INR-587](../testing/README.md#test-inr-587).

### REQ-GEN-009

**Preserve setup configuration. User-approved.** Confirm changes by key name before replacing a different existing value. Preserve declined or unselected keys, generated defaults already set, unrelated lines and comments. Save new keys and confirmed changes. Provision folders only for accepted paths. [VER-GEN-009](../verification/README.md#ver-gen-009)

Legacy alias `REQ-F09-001`. Mapped cases [TEST-GEN-019](../testing/README.md#test-gen-019) · [TEST-GEN-113](../testing/README.md#test-gen-113) · [TEST-GEN-681](../testing/README.md#test-gen-681) · [TEST-GEN-682](../testing/README.md#test-gen-682) · [TEST-GEN-683](../testing/README.md#test-gen-683) · [TEST-GEN-685](../testing/README.md#test-gen-685) · [TEST-GEN-686](../testing/README.md#test-gen-686).

### REQ-GEN-015

**PurpleAir IDs. User-approved.** Accept decimal indexes four to six digits long in all existing PurpleAir ID checks. Use the full index in tracking, archive association, and report labels. Record the range in a numbered SOP revision. [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [VER-GEN-015](../verification/README.md#ver-gen-015)

Legacy alias `REQ-F15-001`. Mapped cases [TEST-DNL-004](../testing/README.md#test-dnl-004) · [TEST-DNL-103](../testing/README.md#test-dnl-103) · [TEST-DNL-802](../testing/README.md#test-dnl-802) · [TEST-GEN-801](../testing/README.md#test-gen-801) · [TEST-INR-803](../testing/README.md#test-inr-803).

### REQ-GEN-017

**Clean startup. User-approved.** Package and report functions must resolve their own dependencies in a fresh R session. Preserve report results, calendar offsets and CSV formats. [VER-GEN-017](../verification/README.md#ver-gen-017)

Legacy alias `REQ-F17-001`. Mapped cases [TEST-DNL-101](../testing/README.md#test-dnl-101) · [TEST-GEN-841](../testing/README.md#test-gen-841) · [TEST-GEN-842](../testing/README.md#test-gen-842) · [TEST-GEN-843](../testing/README.md#test-gen-843) · [TEST-GEN-844](../testing/README.md#test-gen-844) · [TEST-GEN-845](../testing/README.md#test-gen-845) · [TEST-MQL-015](../testing/README.md#test-mql-015).

### REQ-GEN-018

**Installed report templates. User-approved.** Install all six defaults. Setup offers a custom template folder, matching configured files are used for omitted arguments, and explicit template paths take priority. Stage bundled templates in a writable directory. [VER-GEN-018](../verification/README.md#ver-gen-018)

Legacy alias `REQ-F18-001`. Mapped cases [TEST-ANL-865](../testing/README.md#test-anl-865) · [TEST-GEN-021](../testing/README.md#test-gen-021) · [TEST-GEN-112](../testing/README.md#test-gen-112) · [TEST-GEN-861](../testing/README.md#test-gen-861) · [TEST-GEN-862](../testing/README.md#test-gen-862) · [TEST-GEN-863](../testing/README.md#test-gen-863) · [TEST-GEN-864](../testing/README.md#test-gen-864) · [TEST-MQL-234](../testing/README.md#test-mql-234).

### REQ-GEN-019

**SMTP recipient array. User-approved API contract.** Both SMTP2GO helpers send `to` as a flat JSON array of strings for one or more recipients. Cite the provider contract beside recipient normalization in source. [DOC-GEN-003](../documentation/README.md#doc-gen-003) · [VER-GEN-019](../verification/README.md#ver-gen-019)

Legacy alias `REQ-F19-001`. Mapped cases [TEST-GEN-014](../testing/README.md#test-gen-014) · [TEST-GEN-881](../testing/README.md#test-gen-881) · [TEST-MQL-111](../testing/README.md#test-mql-111) · [TEST-MQL-208](../testing/README.md#test-mql-208) · [TEST-MQL-231](../testing/README.md#test-mql-231).

### REQ-GEN-020

**Report send acceptance. User-approved.** Monthly and weekly reports record `SendReport` after confirmed acceptance. PDF-only runs stay eligible for a later send. Failures or unconfirmed sends raise before the log action. [REQ-GEN-119](#req-gen-119) · [VER-GEN-020](../verification/README.md#ver-gen-020)

Legacy alias `REQ-F20-001`. Mapped cases [TEST-GEN-014](../testing/README.md#test-gen-014) · [TEST-MQL-111](../testing/README.md#test-mql-111) · [TEST-MQL-208](../testing/README.md#test-mql-208) · [TEST-MQL-230](../testing/README.md#test-mql-230) · [TEST-MQL-231](../testing/README.md#test-mql-231) · [TEST-MQL-232](../testing/README.md#test-mql-232) · [TEST-MQL-233](../testing/README.md#test-mql-233) · [TEST-MQL-901](../testing/README.md#test-mql-901) · [TEST-MQL-902](../testing/README.md#test-mql-902) · [TEST-MQL-903](../testing/README.md#test-mql-903).

### REQ-GEN-104

**Qualtrics upload folder. User-approved.** Use the selected upload root throughout each workflow for local logs, roster/question files and snapshots as applicable. Default to `UPLOAD_ROOT_FOLDER`. The weekly template updater accepts legacy `log_root_folder` as the default for `upload_root_folder`. The source workbook follows [REQ-GEN-004](#req-gen-004). [VER-GEN-004](../verification/README.md#ver-gen-004)

Legacy alias `REQ-F04-002`. Mapped cases [TEST-MQL-017](../testing/README.md#test-mql-017) · [TEST-MQL-018](../testing/README.md#test-mql-018) · [TEST-MQL-207](../testing/README.md#test-mql-207) · [TEST-MQL-221](../testing/README.md#test-mql-221) · [TEST-MQL-223](../testing/README.md#test-mql-223) · [TEST-MQL-224](../testing/README.md#test-mql-224) · [TEST-MQL-226](../testing/README.md#test-mql-226) · [TEST-MQL-228](../testing/README.md#test-mql-228) · [TEST-MQL-229](../testing/README.md#test-mql-229) · [TEST-MQL-589](../testing/README.md#test-mql-589) · [TEST-MQL-591](../testing/README.md#test-mql-591) · [TEST-WQL-110](../testing/README.md#test-wql-110) · [TEST-WQL-590](../testing/README.md#test-wql-590).

### REQ-GEN-109

**SMTP setup. User-approved.** Explain API key creation and sender verification before collecting `SMTP_API` and `SMTP_SENDER` when SMTP is selected. Apply [REQ-GEN-009](#req-gen-009) to both settings. [DOC-GEN-003](../documentation/README.md#doc-gen-003) · [VER-GEN-009](../verification/README.md#ver-gen-009)

Legacy alias `REQ-F09-002`. Mapped cases [TEST-GEN-019](../testing/README.md#test-gen-019) · [TEST-GEN-684](../testing/README.md#test-gen-684).

### REQ-GEN-117

**Minimum R version. User-approved.** Declare R 4.4.0 or later in `DESCRIPTION`, verify package and dependency constraints on 4.4.0, and retain the standalone version note for manuscript revisions. The verified R 4.4.0 baseline supersedes the earlier 4.4.2 decision. [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [VER-GEN-313](../verification/README.md#ver-gen-313)

Legacy alias `REQ-F17-002`. Mapped cases [TEST-DNL-101](../testing/README.md#test-dnl-101) · [TEST-GEN-846](../testing/README.md#test-gen-846) · [TEST-GEN-913](../testing/README.md#test-gen-913).

### REQ-GEN-119

**SMTP failures in HTTP 200. User-approved API contract.** Raise an actionable error when the body reports a positive failed count or failure details. Include available counts and details, preserve the parsed success reply, and document the error. Report-level acceptance requires a confirmed successful submission under [REQ-GEN-020](#req-gen-020). [DOC-GEN-003](../documentation/README.md#doc-gen-003) · [VER-GEN-019](../verification/README.md#ver-gen-019)

Legacy alias `REQ-F19-002`. Mapped cases [TEST-GEN-014](../testing/README.md#test-gen-014) · [TEST-GEN-882](../testing/README.md#test-gen-882) · [TEST-GEN-883](../testing/README.md#test-gen-883) · [TEST-MQL-111](../testing/README.md#test-mql-111) · [TEST-MQL-208](../testing/README.md#test-mql-208) · [TEST-MQL-232](../testing/README.md#test-mql-232).

### REQ-GEN-120

**Selected period and saved inputs. User-approved.** Default to the current reference date and accept an explicit date. Reject future dates before requests or writes. The reference period is the current calendar week or month for Qualtrics and analysis, and the previous month for downloads and instant reports. Use the selected period's saved inputs. Honor a completed download or accepted report send for that period. Historical monthly Qualtrics PDFs may read the active unresolved-monitor list and must preserve it. [VER-GEN-020](../verification/README.md#ver-gen-020)

Legacy alias `REQ-F20-002`. Mapped cases [TEST-ANL-908](../testing/README.md#test-anl-908) · [TEST-DNL-001](../testing/README.md#test-dnl-001) · [TEST-DNL-104](../testing/README.md#test-dnl-104) · [TEST-DNL-105](../testing/README.md#test-dnl-105) · [TEST-DNL-106](../testing/README.md#test-dnl-106) · [TEST-DNL-906](../testing/README.md#test-dnl-906) · [TEST-GEN-907](../testing/README.md#test-gen-907) · [TEST-MQL-017](../testing/README.md#test-mql-017) · [TEST-MQL-204](../testing/README.md#test-mql-204) · [TEST-MQL-228](../testing/README.md#test-mql-228) · [TEST-MQL-229](../testing/README.md#test-mql-229) · [TEST-MQL-231](../testing/README.md#test-mql-231) · [TEST-MQL-234](../testing/README.md#test-mql-234) · [TEST-MQL-904](../testing/README.md#test-mql-904) · [TEST-MQL-905](../testing/README.md#test-mql-905) · [TEST-WQL-110](../testing/README.md#test-wql-110) · [TEST-INR-812](../testing/README.md#test-inr-812).

### REQ-GEN-213

**Report clock. User-approved.** Default analysis and both instant reports to fixed UTC−05:00. An explicit `timezone` selects an IANA zone. Convert before assigning date, weekday or hour. Instant-report queries translate the local previous month, bounded by the exclusive next-month start, to UTC. Use the selected clock on axes, last-seen times, archive samples and plot warnings. Archive input filenames and coverage use the UTC download calendar. [VER-ANL-013](../verification/README.md#ver-anl-013) · [REQ-DNL-403](#req-dnl-403)

Legacy alias `REQ-F13-003`. Mapped cases [TEST-ANL-770](../testing/README.md#test-anl-770) · [TEST-ANL-771](../testing/README.md#test-anl-771) · [TEST-ANL-773](../testing/README.md#test-anl-773) · [TEST-DNL-001](../testing/README.md#test-dnl-001) · [TEST-DNL-002](../testing/README.md#test-dnl-002) · [TEST-GEN-775](../testing/README.md#test-gen-775) · [TEST-INR-108](../testing/README.md#test-inr-108) · [TEST-INR-772](../testing/README.md#test-inr-772) · [TEST-INR-774](../testing/README.md#test-inr-774) · [TEST-INR-776](../testing/README.md#test-inr-776).

### REQ-GEN-220

**Workbook extent and report rules. User-approved.** Read supported columns from row 2 headers through the last occupied row, with type inference across the range. A literal asterisk in an answer remains the abnormal marker. Instant report Appendix B samples up to five rows per sensor from the archive on each render. [VER-GEN-020](../verification/README.md#ver-gen-020)

Legacy alias `REQ-F20-003`. Mapped cases [TEST-GEN-003](../testing/README.md#test-gen-003) · [TEST-GEN-909](../testing/README.md#test-gen-909) · [TEST-GEN-910](../testing/README.md#test-gen-910) · [TEST-MQL-205](../testing/README.md#test-mql-205) · [TEST-MQL-206](../testing/README.md#test-mql-206) · [TEST-MQL-230](../testing/README.md#test-mql-230) · [TEST-INR-808](../testing/README.md#test-inr-808) · [TEST-INR-809](../testing/README.md#test-inr-809).

### REQ-GEN-301

**Calendar helpers. Documented.** Return the requested representation of previous-month bounds and duration. Use an independent calendar oracle including leap months and the documented last-second and exclusive next-month modes. [DOC-DNL-002](../documentation/README.md#doc-dnl-002)

Legacy alias `REQ-UT-001`. Mapped cases [TEST-DNL-001](../testing/README.md#test-dnl-001) · [TEST-GEN-911](../testing/README.md#test-gen-911) · [TEST-GEN-912](../testing/README.md#test-gen-912).

### REQ-GEN-311

**Email attachments. Documented.** Provide the expected Base64 bytes, filename and MIME type in the SMTP payload. [DOC-GEN-003](../documentation/README.md#doc-gen-003)

Legacy alias `REQ-UT-011`. Mapped cases [TEST-GEN-014](../testing/README.md#test-gen-014).

### REQ-GEN-314

**Setup schema. Documented.** Provision and validate the standard folder, CSV and workbook structures. Preserve existing CSV files. [DOC-GEN-002](../documentation/README.md#doc-gen-002)

Legacy alias `REQ-UT-014`. Mapped cases [TEST-GEN-020](../testing/README.md#test-gen-020).

### REQ-GEN-319

**Directory and site code helpers. Documented.** Create the requested local directory and return unique, nonempty reference shortcodes as appropriate. [DOC-GEN-002](../documentation/README.md#doc-gen-002)

Legacy alias `REQ-UT-019`. Mapped cases [TEST-GEN-003](../testing/README.md#test-gen-003).

### REQ-GEN-320

**Portable offline package tests. User-requested.** Run installed-package checks on Windows, macOS, and Linux, including the [REQ-GEN-117](#req-gen-117) minimum on Linux. Provider checks use local fixtures or in-memory requests, synthetic credentials, and temporary files. Tests that render a PDF use a provisioned Pandoc and pdfLaTeX toolchain. Routine CRAN checks run the portable suite with rendering-specific cases skipped. [CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html) · [Writing R Extensions](https://cran.r-project.org/doc/manuals/R-exts.html#Writing-portable-packages)

Mapped checks [TEST-GEN-913](../testing/README.md#test-gen-913) · [TEST-MQL-244](../testing/README.md#test-mql-244) · [TEST-WQL-668](../testing/README.md#test-wql-668). [VER-GEN-311](../verification/README.md#ver-gen-311)

### REQ-GEN-321

**Tracking workbook preservation. User-approved.** Setup initializes a missing `CAMNMonitorTracking.xlsx` with the standard worksheets and headers. If the selected records path already contains that workbook, preserve its bytes, including when the user re-enters the same path. [BUG-GEN-121](../known_bugs_and_findings/README.md#bug-gen-121) · [TEST-GEN-682](../testing/README.md#test-gen-682)

### REQ-GEN-322

**Test configuration exclusions. User-approved.** Source tarballs exclude local `.RTestEnviron` and `inst/extdata/.RExtEnvTest` files even when present in the build directory. [BUG-GEN-122](../known_bugs_and_findings/README.md#bug-gen-122)

### REQ-GEN-323

**Sanitized personnel examples. User-approved.** Bundle synthetic personnel details in the workbook and roster. Preserve the public sensor data and the schemas, site identifiers, and roles that support the package workflows. [BUG-GEN-123](../known_bugs_and_findings/README.md#bug-gen-123)

### REQ-GEN-324

**Public workflow interface. User-approved.** Export the entry points in the setup, archive, sensor report, and monthly and weekly Qualtrics reference groups. The help index and website reference use the same public names. [Namespace](../../NAMESPACE) · [Reference configuration](../../_pkgdown.yml) · [VER-GEN-314](../verification/README.md#ver-gen-314)

## download

### REQ-DNL-003

**Incomplete monthly runs. User-approved December 14 and reconfirmed December 15.** Attempt all Clarity and PurpleAir requests, then report the month and affected sensor or organization IDs and their frequencies. Interactive `MANUAL` asks once before writing. `Y` saves available data and records `COMPLETED`, even if every request fails. `N` preserves archive files and log rows and allows retry. Noninteractive `MANUAL` behaves as `N`. Fully successful downloads save and log without confirmation. Empty PurpleAir histories and invalid Clarity reports count as failed requests. This decision supersedes unconditional retry eligibility for failed Clarity or PurpleAir months. [REQ-DNL-103](#req-dnl-103) · [BUG-DNL-003](../known_bugs_and_findings/README.md#bug-dnl-003) · [VER-DNL-306](../verification/README.md#ver-dnl-306)

Legacy alias `REQ-F03-001`. Mapped cases [TEST-DNL-106](../testing/README.md#test-dnl-106) · [TEST-DNL-561](../testing/README.md#test-dnl-561) · [TEST-DNL-562](../testing/README.md#test-dnl-562) · [TEST-DNL-563](../testing/README.md#test-dnl-563) · [TEST-DNL-564](../testing/README.md#test-dnl-564) · [TEST-DNL-565](../testing/README.md#test-dnl-565) · [TEST-DNL-566](../testing/README.md#test-dnl-566) · [TEST-DNL-567](../testing/README.md#test-dnl-567).

### REQ-DNL-007

**Clarity retrieval errors. User-approved.** Both historical retrieval entry points consume the first result URL and warn when extras are returned. Print a pointer to the provider guide. Failed status, poll exhaustion and unavailable files raise actionable errors with report ID and provider reason when available. Monthly orchestration applies [REQ-DNL-003](#req-dnl-003) and [REQ-DNL-103](#req-dnl-103) when a request fails. [VER-DNL-007](../verification/README.md#ver-dnl-007)

Legacy alias `REQ-F07-001`. Mapped cases [TEST-DNL-005](../testing/README.md#test-dnl-005) · [TEST-DNL-105](../testing/README.md#test-dnl-105) · [TEST-DNL-641](../testing/README.md#test-dnl-641) · [TEST-DNL-642](../testing/README.md#test-dnl-642) · [TEST-DNL-643](../testing/README.md#test-dnl-643) · [TEST-DNL-644](../testing/README.md#test-dnl-644) · [TEST-DNL-645](../testing/README.md#test-dnl-645) · [TEST-DNL-646](../testing/README.md#test-dnl-646) · [TEST-DNL-647](../testing/README.md#test-dnl-647).

### REQ-DNL-016

**Offline download tests. User-approved.** Use tracked HTTP fixtures and synthetic configuration. Keep existing dummy input and assertions when removing unused `.RExtEnvTest` reads. [VER-DNL-016](../verification/README.md#ver-dnl-016)

Legacy alias `REQ-F16-001`. Mapped cases [TEST-DNL-101](../testing/README.md#test-dnl-101) · [TEST-DNL-821](../testing/README.md#test-dnl-821) · [TEST-DNL-822](../testing/README.md#test-dnl-822).

### REQ-DNL-103

**Download automation. User-approved.** `automatic_download` overrides `AUTOMATIC_DOWNLOAD`, which falls back to `MANUAL` when unset. Valid values are `MANUAL`, `AUTO_ACCEPT` and `AUTO_REJECT`. Validate before requests and writes. Apply the `Y` and `N` behavior of [REQ-DNL-003](#req-dnl-003) automatically for `AUTO_ACCEPT` and `AUTO_REJECT` respectively on incomplete runs, for both providers. [DOC-DNL-001](../documentation/README.md#doc-dnl-001) · [VER-DNL-306](../verification/README.md#ver-dnl-306)

Legacy alias `REQ-F03-002`. Mapped cases [TEST-DNL-961](../testing/README.md#test-dnl-961) · [TEST-DNL-962](../testing/README.md#test-dnl-962) · [TEST-DNL-963](../testing/README.md#test-dnl-963) · [TEST-DNL-964](../testing/README.md#test-dnl-964).

### REQ-DNL-200

**Recognized Clarity datasources. User-approved.** Warn about unlisted returned sensors and leave them out of the archive. Use the selected workbook's monitor and reference IDs. Archive valid tracked sensor readings even when none of the tracked reference IDs match. [REQ-DNL-304](#req-dnl-304) · [VER-DNL-305](../verification/README.md#ver-dnl-305)

Legacy alias `REQ-CLARITY-TRACKING-001`. Mapped cases [TEST-DNL-951](../testing/README.md#test-dnl-951) · [TEST-DNL-952](../testing/README.md#test-dnl-952).

### REQ-DNL-302

**Time conversion. User-approved.** Parse and process download timestamps in UTC, including input with no explicit offset. Conversion to a requested output timezone preserves the instant and both occurrences of a repeated local hour. [VER-DNL-301](../verification/README.md#ver-dnl-301)

Legacy alias `REQ-UT-002`. Mapped cases [TEST-DNL-002](../testing/README.md#test-dnl-002) · [TEST-DNL-321](../testing/README.md#test-dnl-321) · [TEST-DNL-322](../testing/README.md#test-dnl-322).

### REQ-DNL-303

**Parsed time formats. Documented.** Parse timestamps in the specified input format and zone into the documented output representation. Invalid or ambiguous inputs are tracked in [REQ-DNL-316](#req-dnl-316). [Time parser help](../../man/convert_to_time.Rd)

Legacy alias `REQ-UT-003`. Mapped cases [TEST-DNL-002](../testing/README.md#test-dnl-002).

### REQ-DNL-304

**Clarity partitioning. Documented with user-approved clarification.** Partition measurements by tracked datasource and handle an empty reference match under [REQ-DNL-200](#req-dnl-200). Direct write validation follows [REQ-DNL-318](#req-dnl-318). [VER-DNL-305](../verification/README.md#ver-dnl-305)

Legacy alias `REQ-UT-004`. Mapped cases [TEST-DNL-006](../testing/README.md#test-dnl-006).

### REQ-DNL-305

**Archive file dates. Documented.** Use the first and last dates of the preceding UTC calendar month. Clarity reference filenames use two-digit years. Clarity and PurpleAir sensor names use four-digit years. [VER-DNL-301](../verification/README.md#ver-dnl-301)

**Archive frequency. User-approved.** Daily and hourly selection for Clarity sensors, Clarity reference stations, and PurpleAir uses the filename's averaging-period field. Renaming an upload folder preserves the file's frequency. Readers support the current and legacy layouts and can use a single unambiguous frequency token in other archive filenames. [BUG-DNL-114](../known_bugs_and_findings/README.md#bug-dnl-114) · [TEST-DNL-965](../testing/README.md#test-dnl-965) · [TEST-DNL-966](../testing/README.md#test-dnl-966)

Legacy alias `REQ-UT-005`. Mapped cases [TEST-DNL-006](../testing/README.md#test-dnl-006) · [TEST-DNL-008](../testing/README.md#test-dnl-008) · [TEST-DNL-361](../testing/README.md#test-dnl-361) · [TEST-DNL-381](../testing/README.md#test-dnl-381).

### REQ-DNL-306

**Clarity request payload. Documented.** Include the supplied device or organization ID, report period and frequency in each request. Use the UTC calendar bounds for monthly requests. [DOC-DNL-003](../documentation/README.md#doc-dnl-003) · [REQ-DNL-403](#req-dnl-403)

Legacy alias `REQ-UT-006`. Mapped cases [TEST-DNL-005](../testing/README.md#test-dnl-005) · [TEST-DNL-351](../testing/README.md#test-dnl-351).

### REQ-DNL-307

**PurpleAir status. User-approved.** Accept character or numeric ID vectors and return status fields with the corresponding IDs. Preserve valid zeros and map missing measurements to `NA`. Send the IDs as a single comma-separated `show_only` value. [VER-DNL-302](../verification/README.md#ver-dnl-302)

Legacy alias `REQ-UT-007`. Mapped cases [TEST-DNL-007](../testing/README.md#test-dnl-007) · [TEST-DNL-371](../testing/README.md#test-dnl-371) · [TEST-DNL-372](../testing/README.md#test-dnl-372) · [TEST-DNL-373](../testing/README.md#test-dnl-373).

### REQ-DNL-316

**Malformed provider responses. Open.** Establish handling for invalid or ambiguous timestamps and mismatched fields and row lengths. Approved empty or unidentified Clarity response handling is in [REQ-DNL-318](#req-dnl-318). [DOC-DNL-003](../documentation/README.md#doc-dnl-003)

Legacy alias `REQ-UT-016`.

### REQ-DNL-318

**Clarity input errors. User-approved.** Reject `NULL`, zero rows, and any row with a missing or blank `datasourceId`. A retrieval error identifies the report. The direct reference writer raises before creating output. [REQ-DNL-405](#req-dnl-405) · [VER-DNL-303](../verification/README.md#ver-dnl-303)

Legacy alias `REQ-UT-018`. Mapped cases [TEST-DNL-352](../testing/README.md#test-dnl-352) · [TEST-DNL-362](../testing/README.md#test-dnl-362) · [TEST-DNL-363](../testing/README.md#test-dnl-363).

### REQ-DNL-320

**Archive readers. Documented.** Return the documented archive keys, readings and names by sensor and aggregation period. See unresolved identity policies in [REQ-DNL-418](#req-dnl-418). [DOC-DNL-002](../documentation/README.md#doc-dnl-002)

Legacy alias `REQ-UT-020`. Mapped cases [TEST-DNL-004](../testing/README.md#test-dnl-004).

### REQ-DNL-321

**PurpleAir writer. Documented.** Write the requested table or the documented error CSV to the selected destination when invoked. Monthly policies govern whether the orchestration reaches the writer. [Writer help](../../man/save_aq_to_csv.Rd) · [REQ-DNL-003](#req-dnl-003)

Legacy alias `REQ-UT-021`. Mapped cases [TEST-DNL-008](../testing/README.md#test-dnl-008).

### REQ-DNL-401

**Clarity acquisition handoff. Inferred from workflow and contracts.** Preserve the selected sensor and reference IDs, periods and values across the request-to-archive handoff. [DOC-DNL-002](../documentation/README.md#doc-dnl-002)

Legacy alias `REQ-IT-001`. Mapped cases [TEST-DNL-102](../testing/README.md#test-dnl-102).

### REQ-DNL-402

**PurpleAir acquisition handoff. Inferred from workflow and contracts.** Preserve selected IDs, periods, valid zeros and missing measurements through the archive handoff. [DOC-DNL-002](../documentation/README.md#doc-dnl-002)

Legacy alias `REQ-IT-002`. Mapped cases [TEST-DNL-103](../testing/README.md#test-dnl-103).

### REQ-DNL-403

**Provider month bounds. Documented and user-approved.** Query each frequency from the start of the previous UTC month through the exclusive start of the current UTC month. The archive filename ends on the last calendar date of the requested month. [REQ-DNL-305](#req-dnl-305) · [VER-DNL-301](../verification/README.md#ver-dnl-301)

Legacy alias `REQ-IT-003`. Mapped cases [TEST-DNL-104](../testing/README.md#test-dnl-104) · [TEST-DNL-441](../testing/README.md#test-dnl-441) · [TEST-DNL-442](../testing/README.md#test-dnl-442).

### REQ-DNL-405

**Valid partial Clarity data. User-approved.** Invalid reports under [REQ-DNL-318](#req-dnl-318) count as failed requests. An identified, nonempty report can complete if a tracked sensor has no rows or measurements are missing or unusual. Preserve available measurements including negative NO₂ and missing PM2.5. For a tracked sensor with no rows, write the existing error CSV when its organization report succeeds. Downstream QA/QC evaluates omissions and anomalies. [REQ-DNL-003](#req-dnl-003) · [VER-DNL-303](../verification/README.md#ver-dnl-303)

Legacy alias `REQ-IT-005`. Mapped cases [TEST-DNL-451](../testing/README.md#test-dnl-451) · [TEST-DNL-452](../testing/README.md#test-dnl-452).

### REQ-DNL-406

**Recovery and concurrency. Open.** Decide automatic retry/backoff, replacement or cleanup after partial writes, concurrent writers for one period, pagination and provider schema version compatibility. [REQ-DNL-103](#req-dnl-103) governs incomplete-run acceptance.

Legacy alias `REQ-IT-006`.

### REQ-DNL-408

**Validation order. Documented.** Reject an invalid required workbook or missing folder structure before fetching data or recording completion. [DOC-GEN-002](../documentation/README.md#doc-gen-002)

Legacy alias `REQ-IT-008`. Mapped cases [TEST-DNL-102](../testing/README.md#test-dnl-102) · [TEST-DNL-103](../testing/README.md#test-dnl-103).

### REQ-DNL-410

**Missing-key and date regression. Approved test requirement.** Set missing credentials explicitly and pin the reference clock so test behavior is independent of the caller's environment. [BUG-DNL-107](../known_bugs_and_findings/README.md#bug-dnl-107)

Legacy alias `REQ-IT-010`. Mapped cases [TEST-DNL-101](../testing/README.md#test-dnl-101).

### REQ-DNL-418

**Legacy archive identity. Open.** Establish reader behavior for header-only archives, files with multiple datasource IDs and multiple files for the same sensor, month and frequency. Direct input validation is decided in [REQ-DNL-318](#req-dnl-318).

Legacy archive-policy alias `REQ-UT-018`.

## monthly_qualtrics

### REQ-MQL-001

**Canonical workbook headings. User-approved.** Accept `Data Sharing Setting`, `Location Short Code`, `Short Code` and `Host Contact Person` where applicable in the three Qualtrics readers, preserving association and normalized fields. Legacy casing aliases require a separate decision. [VER-MQL-001](../verification/README.md#ver-mql-001)

Legacy alias `REQ-F01-001`. Mapped cases [TEST-GEN-003](../testing/README.md#test-gen-003) · [TEST-MQL-205](../testing/README.md#test-mql-205) · [TEST-MQL-521](../testing/README.md#test-mql-521) · [TEST-MQL-522](../testing/README.md#test-mql-522) · [TEST-MQL-523](../testing/README.md#test-mql-523).

### REQ-MQL-002

**Unresolved records. User-approved.** An empty category preserves accumulated rows, fields and schema. A nonempty category appends newly flagged records while retaining previously accumulated ones. [REQ-MQL-208](#req-mql-208) covers resolved state. [VER-MQL-002](../verification/README.md#ver-mql-002)

Legacy alias `REQ-F02-001`. Mapped cases [TEST-MQL-017](../testing/README.md#test-mql-017) · [TEST-MQL-206](../testing/README.md#test-mql-206) · [TEST-MQL-230](../testing/README.md#test-mql-230) · [TEST-MQL-541](../testing/README.md#test-mql-541) · [TEST-MQL-542](../testing/README.md#test-mql-542) · [TEST-MQL-543](../testing/README.md#test-mql-543) · [TEST-MQL-544](../testing/README.md#test-mql-544) · [TEST-MQL-545](../testing/README.md#test-mql-545).

### REQ-MQL-008

**Distribution host. User-approved.** Mailing lists, contacts and distributions use the same selected HTTPS host for monthly and weekly sends and reminders. Default to `https://usf.az1.qualtrics.com`. New optional parameters preserve old positional calls. [VER-MQL-008](../verification/README.md#ver-mql-008)

Legacy alias `REQ-F08-001`. Mapped cases [TEST-MQL-015](../testing/README.md#test-mql-015) · [TEST-MQL-202](../testing/README.md#test-mql-202) · [TEST-MQL-224](../testing/README.md#test-mql-224) · [TEST-MQL-661](../testing/README.md#test-mql-661) · [TEST-MQL-662](../testing/README.md#test-mql-662) · [TEST-MQL-663](../testing/README.md#test-mql-663) · [TEST-MQL-664](../testing/README.md#test-mql-664) · [TEST-WQL-665](../testing/README.md#test-wql-665).

### REQ-MQL-201

**Template and snapshot. Documented.** Copy the selected tracking workbook to the monthly snapshot under the upload root. Use the selected question list and public monitors. Carry open issues forward, preserve existing answers, and record a completed update only after the requests succeed. The snapshot helper returns `invisible(TRUE)` on success. [REQ-MQL-315](#req-mql-315) · [VER-MQL-311](../verification/README.md#ver-mql-311) · [VER-MQL-312](../verification/README.md#ver-mql-312)

Legacy alias `REQ-MQ-001`. Mapped cases [TEST-MQL-207](../testing/README.md#test-mql-207) · [TEST-MQL-221](../testing/README.md#test-mql-221) · [TEST-MQL-222](../testing/README.md#test-mql-222).

### REQ-MQL-202

**Survey creation. User-approved.** Download the current hosted template as QSF and import it as a new survey, preserving questions and settings. The separate updater changes the hosted template. Activate the new survey, confirm publication and only then record `CreateSurvey`. Retry with the pending imported ID and skip a later call for an already created month. [REQ-MQL-209](#req-mql-209) · [BUG-MQL-202](../known_bugs_and_findings/README.md#bug-mql-202) · [BUG-MQL-206](../known_bugs_and_findings/README.md#bug-mql-206)

Legacy alias `REQ-MQ-002`. Mapped cases [TEST-MQL-201](../testing/README.md#test-mql-201) · [TEST-MQL-223](../testing/README.md#test-mql-223) · [TEST-MQL-261](../testing/README.md#test-mql-261).

### REQ-MQL-203

**Survey distribution. User-approved.** Send the selected month's survey to the analyst with a Multiple link. Record `SendSurvey` on Qualtrics request acceptance, skip repeats with that marker, and preserve retry eligibility after HTTP 500. [REQ-MQL-008](#req-mql-008) · [VER-MQL-314](../verification/README.md#ver-mql-314) · [VER-MQL-315](../verification/README.md#ver-mql-315)

Legacy alias `REQ-MQ-003`. Mapped cases [TEST-MQL-224](../testing/README.md#test-mql-224) · [TEST-MQL-225](../testing/README.md#test-mql-225) · [TEST-MQL-241](../testing/README.md#test-mql-241).

### REQ-MQL-204

**One analyst and report association. User-approved.** Combine the archived analyst responses and question descriptions with the dated snapshot. Pass the selected month, monitor answers, issue resolutions and notes to reporting. Reject two or more analyst rows in the roster or more than one distinct nonblank `RecipientEmail` in saved monthly responses. Identify the offending file. [VER-MQL-201](../verification/README.md#ver-mql-201)

Legacy alias `REQ-MQ-004`. Mapped cases [TEST-MQL-205](../testing/README.md#test-mql-205) · [TEST-MQL-228](../testing/README.md#test-mql-228) · [TEST-MQL-234](../testing/README.md#test-mql-234) · [TEST-MQL-243](../testing/README.md#test-mql-243) · [TEST-MQL-256](../testing/README.md#test-mql-256) · [TEST-MQL-257](../testing/README.md#test-mql-257).

### REQ-MQL-205

**Review cycle. SOP.** A monthly invitation names and links its current calendar month. The review during its first week concerns the previous month's measurements. [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [VER-MQL-331](../verification/README.md#ver-mql-331)

Legacy alias `REQ-MQ-005`. Mapped cases [TEST-MQL-241](../testing/README.md#test-mql-241).

### REQ-MQL-206

**Checklist eligibility. SOP.** The PurpleAir checklist covers each public network PurpleAir II by its four- to six-digit index. [REQ-GEN-015](#req-gen-015) · [VER-MQL-332](../verification/README.md#ver-mql-332)

Legacy alias `REQ-MQ-006`. Mapped cases [TEST-MQL-242](../testing/README.md#test-mql-242).

### REQ-MQL-207

**Follow-up. SOP.** Show previously flagged issues for review. Record a resolution and note for each occurrence, including a resolved issue. Mark earlier occurrences of the same unresolved problem as resolved under the SOP instructions. [REQ-MQL-204](#req-mql-204) · [VER-MQL-333](../verification/README.md#ver-mql-333)

Legacy alias `REQ-MQ-007`. Mapped cases [TEST-MQL-243](../testing/README.md#test-mql-243).

### REQ-MQL-208

**Tracker retention. User-approved.** `UnresolvedMonitor.csv` can retain rows marked resolved as an issue log. Keep open issues and offer only open ones in the next monthly survey. Historical reports preserve the active tracker under [REQ-GEN-120](#req-gen-120). [BUG-MQL-204](../known_bugs_and_findings/README.md#bug-mql-204) · [VER-MQL-334](../verification/README.md#ver-mql-334)

Legacy alias `REQ-MQ-008`. Mapped cases [TEST-MQL-244](../testing/README.md#test-mql-244).

### REQ-MQL-209

**Handoffs. User-approved.** Before a new import, require a successful `UpdateMonthlyTemplate` entry in the selected calendar month under the selected upload root. `CreateSurvey` gates distribution. `SendSurvey` and an available analyst response gate retrieval. Saved `RetrieveResponse`, `RetrieveQuestionDesc` and the matching snapshot supply report inputs. A generated report and confirmed acceptance precede `SendReport`. The user confirmed ordinary monthly API operation. Live behavior when no response exists and the scheduler's availability check remain open. [REQ-MQL-202](#req-mql-202) · [REQ-MQL-404](#req-mql-404) · [REQ-GEN-020](#req-gen-020) · [BUG-MQL-207](../known_bugs_and_findings/README.md#bug-mql-207) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208) · [VER-MQL-336](../verification/README.md#ver-mql-336)

Legacy alias `REQ-MQ-009`. Mapped cases [TEST-MQL-223](../testing/README.md#test-mql-223) · [TEST-MQL-224](../testing/README.md#test-mql-224) · [TEST-MQL-226](../testing/README.md#test-mql-226) · [TEST-MQL-228](../testing/README.md#test-mql-228) · [TEST-MQL-231](../testing/README.md#test-mql-231) · [TEST-MQL-233](../testing/README.md#test-mql-233) · [TEST-MQL-242](../testing/README.md#test-mql-242) · [TEST-MQL-286](../testing/README.md#test-mql-286).

### REQ-MQL-210

**Question routing. User-approved API contract.** Qualtrics question reads and writes in both monthly and weekly updates use the selected HTTPS origin, defaulting to `https://usf.az1.qualtrics.com`. [VER-MQL-203](../verification/README.md#ver-mql-203) · [DOC-WQL-002](../documentation/README.md#doc-wql-002)

Legacy alias `REQ-MQ-010`. Mapped cases [TEST-MQL-266](../testing/README.md#test-mql-266) · [TEST-MQL-267](../testing/README.md#test-mql-267) · [TEST-MQL-268](../testing/README.md#test-mql-268) · [TEST-MQL-269](../testing/README.md#test-mql-269).

### REQ-MQL-312

**Question and branch helpers. Documented.** Build the documented question and logic objects with correct operators. Preserve existing matrix answers when requested. [DOC-MQL-003](../documentation/README.md#doc-mql-003)

Legacy alias `REQ-UT-012`. Mapped cases [TEST-MQL-015](../testing/README.md#test-mql-015) · [TEST-MQL-016](../testing/README.md#test-mql-016) · [TEST-MQL-203](../testing/README.md#test-mql-203).

### REQ-MQL-313

**Log and roster helpers. Documented.** Select the period's required action records, match paths and return the documented recipient subsets. [DOC-GEN-002](../documentation/README.md#doc-gen-002)

Legacy alias `REQ-UT-013`. Mapped cases [TEST-MQL-017](../testing/README.md#test-mql-017) · [TEST-MQL-204](../testing/README.md#test-mql-204).

### REQ-MQL-315

**Snapshot and open-issue questions. Documented.** Use the selected workbook, correct snapshot date and the open portion of the issue tracker. [REQ-MQL-201](#req-mql-201) · [REQ-MQL-208](#req-mql-208)

Legacy alias `REQ-UT-015`. Mapped cases [TEST-MQL-018](../testing/README.md#test-mql-018).

### REQ-MQL-404

**Retrieve the latest monthly response. User-approved.** Identify the analyst using standard `RecipientEmail`. Choose the latest available response by recorded time. Save question descriptions and same-period file pointers. The scheduler stops automatic retrieval at the deadline. Later submissions affect report inputs only through manual intervention. On provider error or unusable output, including zero rows, raise an error and preserve both previously saved CSVs and log entries without appending retrieval markers. Other malformed shapes and tied response times remain open. [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208) · [BUG-MQL-210](../known_bugs_and_findings/README.md#bug-mql-210) · [VER-MQL-316](../verification/README.md#ver-mql-316) · [VER-MQL-317](../verification/README.md#ver-mql-317)

Legacy alias `REQ-IT-004`. Mapped cases [TEST-MQL-226](../testing/README.md#test-mql-226) · [TEST-MQL-227](../testing/README.md#test-mql-227) · [TEST-MQL-228](../testing/README.md#test-mql-228) · [TEST-MQL-243](../testing/README.md#test-mql-243) · [TEST-MQL-291](../testing/README.md#test-mql-291) · [TEST-WQL-110](../testing/README.md#test-wql-110).

### REQ-MQL-405

**Monthly QA PDF layout. User-approved.** Keep monthly Data QA table text within the cell boundaries and the printable page. Use compact cell padding and thin separators. Preserve the report sections, tracking identifiers, answers, notes and status highlights. The supplied December 2026 PDF establishes the layout defect, including the Clarity health table on pages 6 and 7. [BUG-MQL-213](../known_bugs_and_findings/README.md#bug-mql-213) · [TEST-MQL-991](../testing/README.md#test-mql-991)

### REQ-MQL-406

**Caller-owned credentials. User-approved.** Monthly retrieval reads the session's configured Qualtrics API key and base URL and preserves both settings. Setup owns credential configuration. The retrieval entry point takes the upload root, survey ID and date. [BUG-MQL-214](../known_bugs_and_findings/README.md#bug-mql-214) · [TEST-MQL-992](../testing/README.md#test-mql-992) · [REQ-WQL-409](#req-wql-409)

## weekly_qualtrics

### REQ-WQL-322

**Month-end link expiry. User-approved.** The shared distribution helper sets expiry one calendar month from the current UTC date and time. If the next month lacks that day, use its last day and keep the same UTC time. Use the UTC calendar even when R is configured for a different time zone. [BUG-MQL-110](../known_bugs_and_findings/README.md#bug-mql-110) · [TEST-MQL-015](../testing/README.md#test-mql-015) · [VER-WQL-312](../verification/README.md#ver-wql-312)

Legacy alias `REQ-UT-022`.

### REQ-WQL-409

**Caller-owned credentials. User-approved December 15, 2026.** Weekly retrieval uses the session's preconfigured Qualtrics credentials and base URL and leaves them unchanged on success or failure. The caller configures the desired account before retrieval. The retrieval entry point takes the date and upload root. Both the unit regression and retrieval-to-report replay passed offline. [BUG-WQL-105](../known_bugs_and_findings/README.md#bug-wql-105) · [TEST-WQL-666](../testing/README.md#test-wql-666) · [TEST-WQL-110](../testing/README.md#test-wql-110)

Legacy alias `REQ-IT-009`.

### REQ-WQL-410

**Weekly workflow authority. Partly documented, partly open.** Weekly retrieval saves the most recent submission per recipient and its question-description data. Resolve the period boundary, recipient roster, template-update prerequisite, link type and deadline using weekly authority first. [DOC-WQL-001](../documentation/README.md#doc-wql-001) · [REQ-WQL-411](#req-wql-411) · [REQ-WQL-412](#req-wql-412)

### REQ-WQL-411

**Preserve weekly data on a zero-row export. User-approved.** Raise a clear error when an export returns zero rows, even when the response columns and question map are valid. Preserve both saved CSVs and the weekly log, and leave retrieval eligible for a retry. A subsequent nonempty export saves both files and records the two retrieval pointers. [TEST-WQL-111](../testing/README.md#test-wql-111) · [BUG-WQL-106](../known_bugs_and_findings/README.md#bug-wql-106)

### REQ-WQL-412

**Confirm publication before completing weekly creation. User-approved.** Keep the survey ID returned by a successful QSF import for retry. Record `CreateSurvey` only after Qualtrics confirms publication of that ID. Sending stays ineligible while publication is pending. A retry uses the saved ID and records one completion after confirmed publication. [TEST-WQL-667](../testing/README.md#test-wql-667) · [BUG-WQL-107](../known_bugs_and_findings/README.md#bug-wql-107) · [REQ-MQL-202](#req-mql-202)

### REQ-WQL-413

**Retry rejected weekly invitations. User-approved.** A distribution request rejected with HTTP 500 leaves the weekly send log unchanged. A later accepted distribution for the published survey and eligible hosts records one `SendSurvey` entry. Subsequent calls for that week skip distribution. [TEST-WQL-669](../testing/README.md#test-wql-669) · [VER-WQL-311](../verification/README.md#ver-wql-311)

## analysis_report

### REQ-ANL-012

**Averaging-period labels. User-approved.** Keep the 35 µg/m³ PM2.5 line on daily, site-comparison, diurnal and weekday plots and label it as the EPA 24-hour reference. Label the raw and calibrated one-hour NO₂ table calls as hourly. [DOC-ANL-002](../documentation/README.md#doc-anl-002) · [VER-ANL-012](../verification/README.md#ver-anl-012)

Legacy alias `REQ-F12-001`. Mapped cases [TEST-ANL-013](../testing/README.md#test-anl-013) · [TEST-ANL-109](../testing/README.md#test-anl-109) · [TEST-ANL-741](../testing/README.md#test-anl-741) · [TEST-ANL-742](../testing/README.md#test-anl-742) · [TEST-ANL-743](../testing/README.md#test-anl-743) · [TEST-ANL-744](../testing/README.md#test-anl-744) · [TEST-ANL-745](../testing/README.md#test-anl-745).

### REQ-ANL-013

**Descriptive statistics cutoff. User-approved.** Include a reading of 500 in the table. Below each affected graph list the value and original observation timestamp for every PM2.5 or NO₂ reading above 500. Include device and series when needed to identify it. [VER-ANL-013](../verification/README.md#ver-anl-013)

Legacy alias `REQ-F13-001`. Mapped cases [TEST-ANL-013](../testing/README.md#test-anl-013) · [TEST-ANL-761](../testing/README.md#test-anl-761) · [TEST-ANL-762](../testing/README.md#test-anl-762) · [TEST-ANL-763](../testing/README.md#test-anl-763) · [TEST-ANL-764](../testing/README.md#test-anl-764) · [TEST-ANL-765](../testing/README.md#test-anl-765) · [TEST-ANL-766](../testing/README.md#test-anl-766).

### REQ-ANL-113

**Plot display cutoff. User-approved.** Limit display to 60 while calculating boxplot statistics using available values above 60. List readings strictly above 60 with their value and original timestamp. Values above 500 appear in the existing 500 warning list. [REQ-ANL-013](#req-anl-013) · [VER-ANL-013](../verification/README.md#ver-anl-013)

Legacy alias `REQ-F13-002`. Mapped cases [TEST-ANL-013](../testing/README.md#test-anl-013) · [TEST-ANL-764](../testing/README.md#test-anl-764) · [TEST-ANL-767](../testing/README.md#test-anl-767) · [TEST-ANL-768](../testing/README.md#test-anl-768) · [TEST-ANL-769](../testing/README.md#test-anl-769).

### REQ-ANL-115

**PurpleAir field provenance. User-approved.** Identify calibrated daily `pm2.5_alt` as the ALT-CF3 estimate, linking the method at the start of the relevant statistics section. [DOC-ANL-002](../documentation/README.md#doc-anl-002) · [VER-GEN-015](../verification/README.md#ver-gen-015)

Legacy alias `REQ-F15-002`. Mapped cases [TEST-ANL-109](../testing/README.md#test-anl-109) · [TEST-ANL-804](../testing/README.md#test-anl-804).

### REQ-ANL-201

**Report destination. User-approved.** Write both PDFs to `CSV/Analysis-Report/YYYY-MM/` under the selected upload root. Use the data month in the report timezone. Setup offers to create the base folder and rendering creates the month directory as needed. Keep bundled filenames and honor custom template output formats. [DOC-ANL-001](../documentation/README.md#doc-anl-001)

Legacy alias `REQ-AR-001`. Mapped cases [TEST-ANL-773](../testing/README.md#test-anl-773) · [TEST-ANL-971](../testing/README.md#test-anl-971) · [TEST-ANL-972](../testing/README.md#test-anl-972) · [TEST-GEN-864](../testing/README.md#test-gen-864).

### REQ-ANL-202

**Paired plot labels. Recorded correction.** Render both PDFs without the observed ggplot2 unknown-label diagnostic. Identify the raw and calibrated series and preserve the charts and cutoff notes. [BUG-ANL-021](../known_bugs_and_findings/README.md#bug-anl-021)

Legacy alias `REQ-AR-002`. Mapped cases [TEST-ANL-764](../testing/README.md#test-anl-764) · [TEST-ANL-767](../testing/README.md#test-anl-767) · [TEST-ANL-769](../testing/README.md#test-anl-769) · [TEST-ANL-865](../testing/README.md#test-anl-865) · [TEST-GEN-863](../testing/README.md#test-gen-863).

### REQ-ANL-310

**Descriptive statistics. Inferred.** Summarize eligible measurements using independently justified counts and statistics. Quantile interpolation and other unspecified QA policy remain open under [REQ-INR-317](#req-inr-317). [REQ-ANL-013](#req-anl-013)

Legacy alias `REQ-UT-010`. Mapped cases [TEST-ANL-013](../testing/README.md#test-anl-013).

### REQ-ANL-313

**Calibrated-only references. User-approved.** Reference readings appear in calibrated tables and charts whether raw input is absent or unexpectedly populated. Exclude them from raw tables, charts and raw cutoff lists. Explain this in the Descriptive Statistics note. [VER-ANL-013](../verification/README.md#ver-anl-013)

Legacy alias `REQ-F13-004`. Mapped cases [TEST-ANL-013](../testing/README.md#test-anl-013) · [TEST-ANL-109](../testing/README.md#test-anl-109) · [TEST-ANL-777](../testing/README.md#test-anl-777) · [TEST-ANL-778](../testing/README.md#test-anl-778) · [TEST-ANL-779](../testing/README.md#test-anl-779) · [TEST-ANL-780](../testing/README.md#test-anl-780).

### REQ-ANL-407

**Scientific comparability. Open.** Define provider calibration equivalence and QA handling of invalid measurements, provisional flags and non-finite values. Deployment-aware completeness beyond the current calendar rule is open. [REQ-INR-014](#req-inr-014) · [DOC-ANL-002](../documentation/README.md#doc-anl-002)

Legacy alias `REQ-IT-007`.

### REQ-ANL-408

**Combined report ordering. User-approved.** Apply the project site priorities in `sort_combined_info()` to the monitor metadata. Use `DeviceID` to match daily and hourly readings and return them in the same order as the sorted metadata. [BUG-ANL-024](../known_bugs_and_findings/README.md#bug-anl-024) · [TEST-ANL-973](../testing/README.md#test-anl-973)

### REQ-ANL-409

**PurpleAir analysis field names. User-approved.** Use `pm2_5ConcMass1HourMean.raw` for hourly `pm2.5_atm` and `pm2_5ConcMass24HourMean.raw` for daily `pm2.5_atm`. Use the corresponding `.value` names for `pm2.5_alt`. Retain the source columns. Apply the hourly rename directly. [BUG-ANL-025](../known_bugs_and_findings/README.md#bug-anl-025) · [TEST-ANL-974](../testing/README.md#test-anl-974) · [TEST-ANL-109](../testing/README.md#test-anl-109)

## instant_report

### REQ-INR-005

**Clarity temperature. User-approved.** Keep Clarity values and explicit thresholds in Celsius. Default spike cutoff is strictly above 60 °C. Label the temperature axis in Celsius and derive its range from observations. [VER-INR-005](../verification/README.md#ver-inr-005)

Legacy alias `REQ-F05-001`. Mapped cases [TEST-INR-011](../testing/README.md#test-inr-011) · [TEST-INR-108](../testing/README.md#test-inr-108) · [TEST-INR-601](../testing/README.md#test-inr-601) · [TEST-INR-602](../testing/README.md#test-inr-602) · [TEST-INR-603](../testing/README.md#test-inr-603) · [TEST-INR-604](../testing/README.md#test-inr-604).

### REQ-INR-006

**Clarity internal humidity. User-approved.** Treat `relHumidInternal1HourMean.raw` as hourly humidity. Flag it only above the default of 101% or its explicit `humidity_threshold` override. [VER-INR-006](../verification/README.md#ver-inr-006)

The user accepted the fixed 0–101% Appendix A humidity plot range. Readings above that display range still reach QA and the report data. [Clarity template](../../inst/report-templates/Report_ClarityTemplate.Rmd#L54) · [VER-INR-023](../verification/README.md#ver-inr-023)

Legacy alias `REQ-F06-001`. Mapped cases [TEST-INR-011](../testing/README.md#test-inr-011) · [TEST-INR-108](../testing/README.md#test-inr-108) · [TEST-INR-621](../testing/README.md#test-inr-621) · [TEST-INR-622](../testing/README.md#test-inr-622) · [TEST-INR-623](../testing/README.md#test-inr-623).

### REQ-INR-010

**Completeness colors. User-approved SOP boundary.** Complete and issue-free is green. Missing-only summaries are yellow at or above 75% coverage and red below 75%. Apply to recent checks and archived completeness in both instant reports. [VER-INR-010](../verification/README.md#ver-inr-010)

Legacy alias `REQ-F10-001`. Mapped cases [TEST-INR-107](../testing/README.md#test-inr-107) · [TEST-INR-701](../testing/README.md#test-inr-701) · [TEST-INR-702](../testing/README.md#test-inr-702) · [TEST-INR-703](../testing/README.md#test-inr-703) · [TEST-INR-704](../testing/README.md#test-inr-704).

### REQ-INR-011

**Approved anomaly rules. User-approved and recorded in SOP v4.** Use the inclusive 95% monotonic trend threshold, more than 12 elapsed hours for flat runs, and strict PM2.5 spike cutoff above 100 µg/m³. [DOC-INR-002](../documentation/README.md#doc-inr-002) · [VER-INR-011](../verification/README.md#ver-inr-011)

Legacy alias `REQ-F11-001`. Mapped cases [TEST-INR-011](../testing/README.md#test-inr-011) · [TEST-INR-012](../testing/README.md#test-inr-012).

### REQ-INR-014

**Archived completeness. User-approved.** For each sensor and field, count each expected UTC archive hour once if any row at that hour has a nonmissing value. Ignore invalid, off-grid, repeated and out-of-month timestamps in coverage. Use the full calendar month, including for part-month deployment, and preserve the result categories. [VER-INR-014](../verification/README.md#ver-inr-014)

Legacy alias `REQ-F14-001`. Mapped cases [TEST-INR-009](../testing/README.md#test-inr-009) · [TEST-INR-011](../testing/README.md#test-inr-011) · [TEST-INR-012](../testing/README.md#test-inr-012) · [TEST-INR-107](../testing/README.md#test-inr-107) · [TEST-INR-781](../testing/README.md#test-inr-781) · [TEST-INR-782](../testing/README.md#test-inr-782) · [TEST-INR-783](../testing/README.md#test-inr-783) · [TEST-INR-784](../testing/README.md#test-inr-784) · [TEST-INR-785](../testing/README.md#test-inr-785).

### REQ-INR-114

**Hourly continuity. User-approved.** Split repeated values when a gap exceeds one elapsed hour. With the default flat-run threshold, a run must span strictly more than 12 elapsed hours. [REQ-INR-011](#req-inr-011) · [VER-INR-014](../verification/README.md#ver-inr-014)

Legacy alias `REQ-F14-002`. Mapped cases [TEST-INR-010](../testing/README.md#test-inr-010) · [TEST-INR-012](../testing/README.md#test-inr-012) · [TEST-INR-786](../testing/README.md#test-inr-786) · [TEST-INR-787](../testing/README.md#test-inr-787).

### REQ-INR-308

**Headers and expected timestamps. Documented.** Check required provider headers and report missing expected timestamps under the helper contracts. Use the grid rules in [REQ-INR-014](#req-inr-014) for archived completeness.

**Instant Report Table 3 archive headers. User-confirmed December 17, 2026.** For both daily and hourly archives, PurpleAir requires `time_stamp` and `sensor_index` along with humidity, temperature, and all three PM2.5 fields. Clarity requires the raw and calibrated forms of PM2.5, NO₂, temperature, and humidity for each frequency, along with the documented metadata fields. [SOP v6](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v6 Full Automation.docx>) · [BUG-INR-018](../known_bugs_and_findings/README.md#bug-inr-018) · [BUG-INR-019](../known_bugs_and_findings/README.md#bug-inr-019)

Legacy alias `REQ-UT-008`. Mapped cases [TEST-INR-011](../testing/README.md#test-inr-011) · [TEST-INR-012](../testing/README.md#test-inr-012) · [TEST-INR-806](../testing/README.md#test-inr-806) · [TEST-INR-807](../testing/README.md#test-inr-807).

### REQ-INR-309

**PurpleAir measurements. Documented.** Apply documented PurpleAir thresholds in the provider's measurement units. [DOC-INR-002](../documentation/README.md#doc-inr-002)

Legacy alias `REQ-UT-009`. Mapped cases [TEST-INR-012](../testing/README.md#test-inr-012).

### REQ-INR-317

**Additional QA/QC policy. Open.** Decide quantile details, how to handle non-finite and negative measurements beyond approved preservation rules, and QA classification beyond settled anomaly and completeness thresholds. [REQ-DNL-405](#req-dnl-405) · [REQ-ANL-407](#req-anl-407)

Legacy alias `REQ-UT-017`.

### REQ-INR-318

**Clarity status table legibility. User-approved.** Keep the unmapped device's hardware ID and `DeviceID not fetchable` message readable in the Device ID column. The label may occupy three lines. Adjacent column headings and values must have room to read without overlap. The supplied alarm-history screenshot and requested correction define the layout requirement. SOP v5, section C step 6, identifies table 1.1 as the reference for suspicious alarms. [BUG-INR-015](../known_bugs_and_findings/README.md#bug-inr-015) · [TEST-INR-804](../testing/README.md#test-inr-804)

### REQ-INR-319

**Clarity archive completeness table legibility. User-approved.** Display the Code heading and complete tracking short codes in section 3.1 of the instant PDF. Leave space before the Time heading and its colored cells. Keep all completeness fields and their status colors visible within the page. The user's screenshot shows the overlap this requirement addresses. [BUG-INR-016](../known_bugs_and_findings/README.md#bug-inr-016) · [TEST-INR-805](../testing/README.md#test-inr-805)

### REQ-INR-320

**Instant Report output folder. User-confirmed December 17, 2026.** Save both providers' default PDFs under `CSV/Instant-Report/YYYY-MM` in the upload root. The folder month follows the reference date used in the report filename. [BUG-INR-017](../known_bugs_and_findings/README.md#bug-inr-017) · [TEST-INR-810](../testing/README.md#test-inr-810) · [TEST-INR-811](../testing/README.md#test-inr-811) · [Clarity help](../../man/generate_clarity_instant_report.Rd) · [PurpleAir help](../../man/generate_purple_air_instant_report.Rd)

## miscellaneous

### REQ-MSC-001

**Source of scientific and operational authority. Open.** The investigation found no controlling signed QAPP, SOP effective date or formal supersession record for the material reviewed, approved correction specification or separate downstream application contract. Use the individual recorded user decisions and scope-bounded documentation for established expectations. Route unresolved authority questions using [TEST-GEN-901](../testing/README.md#test-gen-901). [DOC-GEN-001](../documentation/README.md#doc-gen-001)
