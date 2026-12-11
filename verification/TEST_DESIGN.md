# Test design status

Initial step-1 status: no tests were designed or implemented during repository investigation. The user subsequently requested individual decisions and fixes and approved the F-01 canonical-header correction; its scoped regression design follows.

Existing tests and their limitations are inventoried in [TESTS_CONFIGURATION_DATA.md](TESTS_CONFIGURATION_DATA.md). Candidate rules, contradictions, and missing authority are recorded in [REQUIREMENTS.md](REQUIREMENTS.md) and [FINDINGS.md](FINDINGS.md). Only the approved F-01 requirement receives test/traceability entries here; other findings remain unresolved.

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
