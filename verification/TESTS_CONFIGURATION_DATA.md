# Step 1: tests, configuration, fixtures, and data investigation

Investigation date: 2026-12-10 (user timezone: America/New_York).

Scope: repository investigation under `AGENT.md` and `TESTING_PROTOCOL.md` section 1 only. This document records static observations and unresolved questions. No test suite, package workflow, helper script, external API, database, email delivery, setup routine, or report rendering was executed. No production code or tests were changed. Observed source behavior is not a successful behavioral verification.

## Existing test infrastructure

`tests/testthat.R:9-12` loads `testthat` and `CoAirSensor`, then calls `test_check("CoAirSensor")`. `DESCRIPTION:65-66` declares testthat >= 3.0.0 and edition 3. Tests also use the suggested `httptest2` and `mockery` packages.

| Test file under `tests/testthat/` | `test_that` blocks | Static coverage inventory |
| --- | ---: | --- |
| `test-basics.R` | 1 | Only `2 * 2 == 4`; no package behavior |
| `test-Helper_Time.R` | 8 | Previous-month UTC boundaries, date-only/next-month output, POSIXct output, non-UTC offset formatting, timestamp parsing, normal/leap-February hours |
| `test-Helper_File.R` | 6 | Directory creation, mocked Excel normalization, reference shortcodes, Clarity/PurpleAir monitor branches, synthetic archive loading |
| `test-Helper_Email.R` | 4 | Injected SMTP2GO request construction/failure and mocked wrapper payloads/attachments |
| `test-Download_Clarity.R` | 3 | Mocked monthly download; archive counts/names/schema membership and completion log |
| `test-Download_PurpleAir.R` | 2 | Mocked monthly download; archive counts/names/schema membership, empty-data output and completion log |

Total: 24 blocks, including the arithmetic placeholder. Static regex counting found 63 expectation-call sites. This is not a count of executed assertions: helper assertions repeat over output files.

The downloader workflows execute at file top level before their `test_that` blocks (`test-Download_Clarity.R:91-94`; `test-Download_PurpleAir.R:82-85`). Both copy bundled extdata into temporary roots, replace relevant environment variables with temporary roots and redacted sample keys, and use `httptest2::with_mock_api`. Clarity additionally replaces the signed-URL CSV fetch function with local fixture reading (`test-Download_Clarity.R:19-35,86-89`).

Email tests inject fake request functions or temporarily unlock, replace, and relock the internal namespace helper with `on.exit` restoration (`test-Helper_Email.R:78-94`). These are transport/payload tests, not evidence of actual email delivery. The attachment expectation derives encoding and MIME type with the same library helpers as production (`test-Helper_Email.R:159-163`), so it is not an independent encoding oracle.

No existing tests directly exercise scientific correction equations, QC decisions, completeness, anomaly detection, statistical calculations, scientific joins, reference comparison, generated report content, Qualtrics workflows, retries/partial failure/idempotency, DST transitions, or malformed/duplicate timestamps. No explicit skip calls or snapshot tests were found. Failure handling tests cover a simulated SMTP request failure and one fixed PurpleAir empty-data case.

## Findings and unresolved questions

### TD-01: downloader tests depend on an ignored private configuration file

Both `test-Download_Clarity.R:15-16` and `test-Download_PurpleAir.R:15-16` obtain `system.file("extdata", ".RExtEnvTest", package = "CoAirSensor")` and unconditionally call `read.dcf(env_path)`. `.gitignore:57` excludes `inst/extdata/.RExtEnvTest`; `.gitignore:55` excludes `.RTestEnviron`. Both private files are present locally.

The resulting `envs` variable is unused in those test files. Temporary roots and dummy keys are supplied separately later. A clean checkout or package without the private file is therefore likely to fail before the mocked workflow runs, while this local checkout could conceal the dependency. This is a static test-infrastructure finding, not an observed test failure.

Proposed later correction: remove the unnecessary private-file read and make all required fixture configuration explicit and synthetic. Confirm with an isolated clean-checkout baseline in the appropriate later protocol step.

### TD-02: Qualtrics branch references a different workbook header

The bundled `CAMNMonitorTracking.xlsx` MonitorStatus row-2 header is `Data Sharing Setting`. `R/Helper_File.R:114` uses this spelling for PurpleAir. Its Qualtrics branch instead references `Data sharing setting` (`R/Helper_File.R:129`). These are different case-sensitive R column names. Existing branch tests cover only Clarity and PurpleAir (`test-Helper_File.R:54-87`).

Classification: directly observed source/schema discrepancy; execution and affected production workbook variants remain untested. Proposed later correction: reconcile the header with the approved workbook contract and add independent branch coverage.

### TD-03: attached-package assumptions can be concealed by tests

`NAMESPACE` contains only `exportPattern(".*")` and `importFrom(magrittr,"%>%")`. Production uses unqualified `months(1)` at `R/Helper_File.R:262,360`, `R/Download_HelperClarity.R:43,94`, `R/Download_HelperPurpleAir.R:240`, `R/Analysis_CalculateMain.R:70,274`, and `R/Report_GeneratePurpleAir.R:115`; analysis also uses unqualified `days()`. Root's executed base-symbol inventory in `verification/BASE_SYMBOLS.txt` confirms that the current R 4.4.2 base environment supplies a `months` generic and `%||%`. The latter is therefore not an undefined operator in this runtime. The period-construction behavior intended by the unqualified `months(1)` calls still lacks an explicit lubridate import.

`test-Helper_File.R:6` attaches `lubridate`, which could conceal required-attachment assumptions in the surrounding session. Classification: static dependency risk requiring an isolated runtime investigation, not a proven executed failure. Approved function qualification/imports should be considered separately from changing test expectations. `DESCRIPTION` declares no minimum R version, leaving compatibility of base `%||%` and other newer language features on older R versions unresolved.

### TD-04: empty-data and completion semantics lack independent authority

`test-Download_PurpleAir.R:59-66` expects an error-text-only CSV for sensor `150464`, while `:115-120` still expects the monthly log to contain `Complete = "COMPLETED"`. This records current expectations, not an independently established operational policy. Whether empty sensor data permits successful completion must be resolved from project requirements.

### TD-05: setup does not gather an email sender used downstream

`setup_helper()` gathers `SMTP_API` (`R/userSetupHelper.R:157-160`) but not `SMTP_SENDER`, which report-generation functions read. Classification: provisioning/documentation gap; external configuration may be intentional. No assertion about successful delivery is justified.

### TD-06: setup preservation statement conflicts with environment-file writing

`R/userSetupHelper.R:73-74` says setup can be restarted without harm and existing files/sheets will be kept. At `:181-190`, it selects `.RTestEnviron` or the user's `.Renviron` and calls `writeLines(env_vars, env_file)`, replacing existing contents with the newly collected entries. Classification: static operational discrepancy; setup was never invoked. Later work should establish the intended preservation policy and use a temporary file oracle.

### TD-07: fixed workbook ranges encode undocumented capacity assumptions

Source readers use fixed ranges: `R/Helper_File.R:78` uses MonitorStatus `A2:K100`; `:208` uses ReferenceSiteData `A2:E100`; `R/Qualtrics_Helper_Secondary.R:67` uses SitesAndHosts `A2:G100`; `:512` uses MonitorStatus `A2:J100`. The bundled MonitorStatus sheet currently occupies only columns A-I. Whether monitors/hosts beyond row 100 or changing columns are supported is unresolved.

### TD-08: example survey policy fields are blank

All six weekly and 28 monthly example question rows have blank `NotNormalAnswer` fields. These example files therefore do not establish the intended classification policy. They must not be promoted to authoritative QA/QC expectations without further evidence.

## HTTP and measurement fixtures

There are 28 files under `tests/testthat/fixtures/`:

| Fixture family | Count | Inventory |
| --- | ---: | --- |
| `api.purpleair.com/v1/sensors/<id>/history-*.json` | 16 | Eight sensors, each with hourly and daily history |
| `clarity-data-api.clarity.io/v2/report-requests-*-POST.json` | 4 | Initial report responses |
| `clarity-data-api.clarity.io/v2/report-requests/<reportId>.json` | 4 | Completed report responses |
| `amazons3/historical/<reportId>/<reportId>.csv` | 4 | Clarity measurement exports |

PurpleAir fixture metadata records API version `V1.2.0-1.1.45`, `average = 60` or `1440`, and the April 2026 request interval (`start_timestamp = 1775001600`, `end_timestamp = 1777593600`). Fields are `time_stamp, humidity, temperature, pm2.5_alt, pm2.5_atm, pm2.5_cf_1`; package output additionally expects `sensor_index`. Top-level JSON keys include version, timestamps, sensor index, averaging period, privacy flag, fields, and data.

| Sensor ID | Hourly fixture rows | Daily fixture rows |
| --- | ---: | ---: |
| 101281 | 523 | 22 |
| 150464 | 0 | 0 |
| 220159 | 720 | 30 |
| 225211 | 706 | 30 |
| 225235 | 524 | 22 |
| 225243 | 720 | 30 |
| 225839 | 720 | 30 |
| 225843 | 719 | 30 |

All row counts in this table were obtained by parsing the local fixture JSONs; counts for 220159 and 225211 were explicitly rechecked during document preparation. These inventory counts are not independently justified expected scientific outputs.

Clarity initial POST fixtures have `reportStatus = "in-progress"`; the four corresponding GET fixtures have `"succeeded"` and one URL each. Query keys include datasource IDs, start/end time, output frequency, CSV format, and metric-label style. No failed, paginated, multi-URL, or repeated pending-poll fixture was found. Signed URL values were not emitted in investigation output.

| Clarity CSV report ID | Rows | Resolution |
| --- | ---: | --- |
| JBWVGQEQZA | 18,841 | Hourly |
| JB3PMDEN8U | 2,845 | Hourly |
| JBUT7VYDXJ | 785 | Daily |
| JBA76DTATM | 119 | Daily |

Clarity CSVs contain datasource/source/frequency/start/end/location fields and metric triplets `.raw`, `.status`, `.value` for pollutants and meteorology. Hourly and daily metric names differ by `1HourMean` versus `24HourMean`. These are recorded examples, not independently validated scientific reference datasets. Measurement values were not checked against an external oracle in step 1.

## Bundled workbook and CSV structures

`inst/extdata/CAMNMonitorTracking.xlsx` was inspected as an OOXML ZIP archive using workbook relationships and shared-string mappings. Only sheet names, dimensions, physical row counts, and relevant header rows were emitted; observation/personnel rows were not printed.

| Sheet | Used dimension | Physical XML rows | Header inventory |
| --- | --- | ---: | --- |
| MonitorStatus | A2:I54 | 53 | Label; Type; Hardware ID; API ID; Dashboard/API Organization ID; Location Short Code; Deployed Site Location; Data Sharing Setting; Owner |
| ReferenceSiteData | A2:E4 | 3 | Datasource ID; Site Name; Short Code; Collect PM2.5; Collect NO2 |
| SitesAndHosts | A2:G4 | 3 | Header values not emitted |

| Path under `inst/extdata/CSV/` | Data rows | Header/schema |
| --- | ---: | --- |
| `Imports/WeeklyUpdateQuestion.csv` | 6 | QuestionID, SensorType, QuestionTag, QuestionColumnName, NotNormalAnswer |
| `Imports/MonthlyUpdateQuestion.csv` | 28 | Same |
| `Imports/MainPersonnel.csv` | 2 | FirstName, LastName, Email, Role |
| `Imports/UnresolvedMonitor.csv` | 0 | OriginDate, DeviceID, SiteName, Reason, Resolved |
| `Exports/ClarityLog.csv` | 0 | OriginDate, Complete |
| `Exports/PurpleAirLog.csv` | 0 | OriginDate, Complete |
| `Exports/QualtricsWeeklyLog.csv` | 0 | OriginDate, Action, SaveData |
| `Exports/QualtricsMonthlyLog.csv` | 0 | OriginDate, Action, SaveData |
| `Exports/QualtricsUpdateLog.csv` | 0 | OriginDate, Action |

No report outputs or populated logs are bundled. Empty archive/report/Qualtrics/QATimeshift directories exist locally; their presence is not evidence that Git preserves them. `packageHelperCode/status_table.csv` has 30 cleanup-status metadata rows and is not verification evidence.

## Configuration inventory

Only configuration variable names were emitted; credential values were not exposed. `.RTestEnviron` and `inst/extdata/.RExtEnvTest` are present locally and have the following name inventory:

```text
PURPLEAPI
CLARITYAPI
QUALTRICS_BASE_URL
QUALTRICS_API_KEY
QUALTRICS_LIBRARY_ID
QUALTRICS_MESSAGE_ID
QUALTRICS_REMINDER_MESSAGE_ID
QUALTRICS_MAILINGLIST_ID
QUALTRICS_DIRECTORY_ID
QUALTRICS_WEEKLY_TEMPLATE_ID
QUALTRICS_MONTHLY_TEMPLATE_ID
WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID
WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID
WEEKLY_QUALTRICS_TEMPLATE_PA_Q3_ID
WEEKLY_QUALTRICS_TEMPLATE_CL_Q1_ID
WEEKLY_QUALTRICS_TEMPLATE_CL_Q2_ID
WEEKLY_QUALTRICS_TEMPLATE_CL_Q3_ID
SMTP_API
SMTP_SENDER
UPLOAD_ROOT_FOLDER
RECORDS_ROOT_FOLDER
```

Project `.Renviron` and `.Rprofile` were absent. Source also references `HOME` for the production setup destination. No active process environment values were printed.

No CI/CD configuration, dependency lockfile, container specification, or Makefile was found in hidden-file searches excluding Git, RStudio state, generated docs, and fixture JSONs. `_pkgdown.yml` configures the documentation site. Dependency versions are mostly unspecified; `DESCRIPTION:55,60` repeats `tibble`.

The RStudio project uses package/devtools builds (`testPackage.Rproj:18-20`). `.Rbuildignore` excludes generated docs and RStudio/site configuration but contains no explicit exclusion for the investigation artifacts. This observation alone does not establish a package-check failure.

## Supporting scripts and side effects

These scripts were read as text and were not sourced:

- `packageHelperCode/RPackageFunctions.R:2` uninstalls `CoAirSensor`; `:11` loads a private environment file using an absolute path. Later statements build documentation, render a vignette, create graph files, regenerate documentation, and run `devtools::check`. It is not a safe general-purpose test runner.
- `packageHelperCode/testbed_for_tests.R:109` actively calls `httptest2::capture_requests`, which can contact the API and write captured fixtures. Its earlier daily-data assignment is commented out, yet later code uses `temp_list_sensors_data`. It is exploratory code, not a reproducible isolated test suite.
- `packageHelperCode/testTabling.R:126-127` runs concept extraction and writes `status_table.csv` when sourced.
- `packageHelperCode/SensorCountGraph.R:5` uses an external absolute archive path; `:25` estimates sensor count as file count divided by two. The caption states the assumption of one daily and one hourly file per sensor per month. It uses attached plotting packages and is not an automated test.
- `packageHelperCode/testmap.R` is empty.

Pure helpers and mocked HTTP/file workflows appear amenable to local testing after resolving private-file and dependency assumptions. Rendering requires the appropriate templates, R dependencies, Pandoc and LaTeX. Live Qualtrics, sensor API and email workflows require isolation/mocking in later tests. No production database connector or schema migration was found in the searched R/test/helper paths.

## Investigation methods and execution evidence

Commands were read-only, except creation of this investigation document. Material methods included:

```powershell
rg --files tests inst data-raw packageHelperCode
rg --files --hidden -g '!.git/**' -g '!.Rproj.user/**' -g '!docs/**' -g '*yml' -g '*yaml' -g '*lock*' -g '*Docker*' -g '*Make*' -g '*.json' -g '!tests/testthat/fixtures/**'
Get-Content -LiteralPath AGENT.md
Get-Content -LiteralPath TESTING_PROTOCOL.md
Get-Content -LiteralPath DESCRIPTION
Get-Content -LiteralPath tests/testthat.R
Get-Content -LiteralPath NAMESPACE
rg -n 'skip|mock|capture_requests|req_perform|GET\(|POST\(|fetch_survey|send_email|snapshot|expect_snapshot' tests packageHelperCode/testbed_for_tests.R
rg -n 'SitesAndHosts|range =|MonitorStatus|CSV.*Imports|CSV.*Exports|QualtricsMonthlyLog|QualtricsWeeklyLog|QATimeshift|Templates' R/userSetupHelper.R R/Qualtrics_Helper_Secondary.R R/Report_GenerateClarity.R R/Report_GeneratePurpleAir.R
rg -n 'pkgdown::|devtools::|pkgnet|library\(tidyverse\)|ggrepel|geom_text_repel|%\|\|%|\bmonths\(' R packageHelperCode tests
Get-Command R,Rscript,python,python3 -ErrorAction SilentlyContinue
Get-ChildItem -LiteralPath 'C:/Program Files/R' -ErrorAction SilentlyContinue
```

All six test files, ignore files, project/linter configuration, helper scripts, and relevant file/setup source were read with numbered-line output. CSV schemas and row counts were obtained using `Import-Csv` and first-line headers. JSON fixture metadata used `ConvertFrom-Json`, emitting field names, row counts, API version, averaging period, timestamps, and Clarity status/query keys, without printing signed URLs. OOXML structure used `[IO.Compression.ZipFile]::OpenRead`, `xl/workbook.xml`, `xl/_rels/workbook.xml.rels`, `xl/sharedStrings.xml`, and worksheet XML, without executing macros or external links. Configuration name extraction emitted only the left-hand name matching `^\s*([A-Za-z][A-Za-z0-9_.]*)\s*[:=]`; values were not displayed or loaded into the runtime.

Some combined PowerShell commands returned a nonzero status because optional `Get-Command`/directory lookups had missing entries or an `rg` search had no matches; the relevant returned data were inspected. This is not a test failure. R was found under `C:/Program Files/R/R-4.4.2`; `Rscript` was not on the shell PATH. Root records authoritative runtime/dependency metadata separately.

Unperformed: baseline suite execution, package checks, coverage, independent result-oracle construction, new tests, mutation testing, live service integration, report rendering, private configuration loading, and production data validation. These belong to later authorized protocol steps.
