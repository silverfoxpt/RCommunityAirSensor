# Test design status

Initial step-1 status: no tests were designed or implemented during repository investigation. The user subsequently approved F-01 canonical headers, F-02 accumulation preservation and F-03 incomplete-download behavior; their scoped regression designs follow.

Existing tests and their limitations are inventoried in [TESTS_CONFIGURATION_DATA.md](TESTS_CONFIGURATION_DATA.md). Candidate rules, contradictions, and missing authority are recorded in [REQUIREMENTS.md](REQUIREMENTS.md) and [FINDINGS.md](FINDINGS.md). Only approved F-01 through F-03 requirements receive test/traceability entries here; other findings remain unresolved.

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

Two synthetic sensors (555001/SITE-A, 555002/SITE-B) and a fixed run date 2026-05-02 imply an April target. The initial real log contains a hand-written March COMPLETED entry. API/metadata/validation and CSV-export boundaries are stubbed; the real orchestration, month calculation, log read/check/append and console behavior execute. Expected prior-log bytes, two-row successful log, four requests per full attempt and failed sensor/frequency labels are independent examples based on the approved rule, not generated production outputs.

The request stub throws only for named sensor:frequency pairs and records every attempt. The export stub records successful/error export attempts without exercising scientific logic. Failure checks force the run before comparing log bytes (a lazy-evaluation test-order flaw was corrected without changing expectations). Console assertions require one contextual incomplete summary. A failure-to-success retry must make eight total requests, append one completion row, and then skip another call without requests/log changes.

| Test | Input / pass condition | Defect detected |
| --- | --- | --- |
| TC-F03-001 | One daily failure: unchanged log bytes, contextual error, all four request/export attempts | Daily failure ignored or month logged complete |
| TC-F03-002 | One hourly failure: unchanged log and hourly context | Hourly failure ignored |
| TC-F03-003 | Failures at both frequencies: preserve earlier month and identify both | Failure aggregation or reporting loses one frequency |
| TC-F03-004 | Failed attempt then healthy retry then completed skip | False completion suppresses retry, duplicate completion, invalid existing-log guard |
| TC-F03-005 | All-success attempt produces exact prior+target completion rows | New gate incorrectly suppresses success; invalid existing-log guard |
| TC-F03-006 | Existing recorded fixture still writes 16 CSVs and error files, but completion log has zero rows | Old completed-despite-request-errors expectation or broken archive behavior |

The existing fixture expectation changed deliberately under explicit user authority; file/name/schema checks were retained. Offline integration uses synthetic temporary config for F-16 and explicitly attached lubridate for F-17, both documented limitations. The untouched full suite remains blocked by F-16. Five new unit cases pass 41 assertions; two recorded-fixture blocks pass 23 assertions. Four isolated mutations check gating, both frequency paths and console reporting. Live services, successful-empty-response policy, zero-sensor policy, historical log cleanup and performance are outside this decision.
