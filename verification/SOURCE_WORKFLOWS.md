# Source and workflow investigation

Investigation date: 2026-12-10 (America/New_York). Scope: TESTING_PROTOCOL.md step 1 only. This document records static inspection, observed interfaces, and questions for subsequent verification. No production workflows, service requests, tests, package checks, or mutations were executed for this source investigation. An implementation statement below describes observed code, not an independently established requirement or verified result.

## Package surface and source coverage

`DESCRIPTION` identifies `CoAirSensor` 0.1.0, an R package for Clarity/PurpleAir acquisition, quality assurance, surveys, and reporting. There are 31 `R/*.R` files; `Qualtrics_Monthly_SendReminder_DEPRECATED.R` is empty. `NAMESPACE:1` uses `exportPattern(".*")`, and `NAMESPACE:2` imports only magrittr's pipe. Consequently the documented `@export` functions are not the complete intended public/private boundary: many helpers are exposed by the broad pattern. The inventory below groups the inspected files and key symbols; it is not a claim that every branch has been evaluated.

| Source files | Main symbols / responsibilities | Connected boundaries |
| --- | --- | --- |
| `R/setupFolderStructure.R` | `setup_folder_and_file_structure`, `check_folder_and_file_structure`, `setup_excel_file`, `check_excel_file`, `create_csv_with_columns`, `create_excel_with_columns`, `add_excel_new_sheet` | Upload tree, CSV headers, Excel sheet/header layout |
| `R/userSetupHelper.R` | `validate_input`, `ask_yes_no`, `setup_helper` | Interactive configuration and environment-file creation |
| `R/utils-pipe.R` | `%>%` | magrittr operator imported in NAMESPACE |
| `R/Helper_Time.R` | `previous_month_bounds`, `format_timestamp`, `convert_to_time`, `get_last_month_hours` | ISO strings, UTC/local interpretation, previous-month boundaries |
| `R/Helper_File.R` | `create_new_folder`, monitor/reference metadata readers, `get_reference_site_shortcodes`, both `load_*_data_from_archive` functions | Workbook metadata and monthly CSV archives |
| `R/Helper_Email.R` | `.send_email_smtp2go_request`, `send_email_smtp2go`, `send_email_smtp2go_attachment` | SMTP2GO v3 HTTP request and local Base64 attachment encoding |
| `R/Download_HelperClarity.R` | Report POST/poll/download helpers, organization status, datasource splitting, sensor/reference CSV writers | Clarity v2 API, downloaded CSV, reference-site metadata |
| `R/Download_Clarity.R` | `save_clarity_to_csv` | Monthly organization acquisition, daily/hourly archives, completion log |
| `R/Download_HelperPurpleAir.R` | `get_single_sensor_data_custom`, `get_multi_sensors_status`, `save_aq_to_csv` | PurpleAir v1 history/status, response fields/data arrays, CSV files |
| `R/Download_PurpleAir.R` | `save_purpleAir_to_csv` | Monthly per-sensor history requests, daily/hourly archives, completion log |
| `R/Report_HelperClarity.R` | `test_sensor_malfunction_result_report_clarity`, header/completeness helpers | Hourly Clarity fields, anomaly indicators, missing/duplicate timestamps |
| `R/Report_HelperPurpleAir.R` | `test_sensor_malfunction_result_report_purpleAir`, timestamp-range/header/completeness helpers | PurpleAir history fields and expected timestamp grid |
| `R/Report_GenerateClarity.R` | `generate_clarity_instant_report` | Live status/history plus archived data to Clarity R Markdown report |
| `R/Report_GeneratePurpleAir.R` | `generate_purple_air_instant_report` | Live status/history plus archived data to PurpleAir R Markdown report |
| `R/Analysis_CalculateMain.R` | `load_data_from_month_clarity`, `load_data_from_month_purpleAir`, `render_monthly_analysis_reports` | Archived daily/hourly data plus metadata to PM2.5/NO2 report templates |
| `R/Analysis_HelperFunction.R` | `sort_combined_info`, `combine_and_sort`, `duplicate_data`; table/box/scatter/diurnal/weekly/site plotting helpers | Combined sensor/reference groupings and scientific report presentation |
| `R/Qualtrics_Helper_Main.R` | Survey/question/QSF/flow/contact/mailing-list CRUD, activation, publication, distribution, question-body builders | Qualtrics v3 API; default hosts vary between `usf.az1` and `iad1` |
| `R/Qualtrics_Helper_LogicAndFlow.R` | Display/email/branch/block/flow logic builders, matrix configuration and `custom_update_matrix_question_qualtrics` | Survey payloads, personnel/sensor mappings, question IDs |
| `R/Qualtrics_Helper_Secondary.R` | CSV/log readers/writers, personnel/site/question/response readers, `get_merge_personnel_sensor_list`, `concentrate_unresolved_monitor_qualtrics` | Monthly workbook snapshots, response files, action logs, unresolved-monitor state |
| `R/Qualtrics_Weekly_UpdateTemplateSurvey.R` | `qualtrics_update_weekly_template_survey` | Configured template question IDs and matrix rows/logging |
| `R/Qualtrics_Weekly_CreateSurvey.R` | `qualtrics_create_weekly_survey` | Weekly QSF copy, activation/publication, `CreateSurvey` log |
| `R/Qualtrics_Weekly_SendSurvey.R` | `qualtrics_send_weekly_survey` | Weekly survey/log/personnel to mailing list and distribution |
| `R/Qualtrics_Weekly_RetrieveSurvey.R` | `qualtrics_retrieve_weekly_response` | qualtRics response export/column map to response/description CSV and logs |
| `R/Qualtrics_Weekly_SendReminder.R` | `qualtrics_send_reminder_email` | Weekly response/log checks to unresponsive-contact distribution |
| `R/Qualtrics_Weekly_GenerateReport.R` | `qualtrics_concentrate_data_from_responses_weekly`, `qualtrics_generate_weekly_report` | Responses plus personnel/site metadata to PDF and optional email |
| `R/Qualtrics_Monthly_UpdateTemplateSurvey.R` | `copy_original_QAMonitorFile`, `update_list_unresolved_monitor_qualtrics`, `qualtrics_update_monthly_template_survey` | Workbook snapshot, unresolved-monitor questions, monthly template/log |
| `R/Qualtrics_Monthly_CreateSurvey.R` | `qualtrics_create_monthly_survey` | Monthly QSF copy, activation/publication, `CreateSurvey` log |
| `R/Qualtrics_Monthly_SendSurvey.R` | `qualtrics_send_monthly_survey` | Monthly survey/log/analyst list to mailing list and distribution |
| `R/Qualtrics_Monthly_RetrieveSurvey.R` | `qualtrics_retrieve_monthly_response` | qualtRics export/column map to monthly response/description CSV and logs |
| `R/Qualtrics_Monthly_GenerateReport.R` | `qualtrics_concentrate_monthly_data_from_responses`, `qualtrics_generate_monthly_report` | Monthly answers and prior unresolved records to PDF, replacement unresolved CSV, optional email |
| `R/Qualtrics_Monthly_SendReminder_DEPRECATED.R` | Empty file | No implemented monthly reminder here |

## Dataflow across modules

### Shared setup and metadata

`setup_helper()` configures upload/records locations and service variables. Setup functions create CSV files and `CAMNMonitorTracking.xlsx`; validation functions are called by acquisition/report entry points. Monitor metadata readers turn `API ID`, organization ID, and location fields into `DeviceID`, `OrgID`, `ShortCode`, and `SiteName` (`R/Helper_File.R:72-137`). Clarity devices are filtered by CN label/D device prefix/organization ID; PurpleAir by PA label/numeric ID/public data sharing. Co-location comes from the reference sheet, and park classification comes from a substring in the deployed-site name. These observed filters affect which sensors are ever downloaded or reported.

Metadata readers use fixed ranges (`A2:K100` for MonitorStatus; `A2:E100` for ReferenceSiteData), so sheet layout and row-count limits are part of the actual integration surface. The setup-created MonitorStatus schema has nine named columns, while readers allow extra columns within the range. No database client, SQL DDL, or database-backed persistence was found in the inspected source/data/template paths; persistence here is Excel, CSV, and generated reports.

### Clarity acquisition and reporting

`save_clarity_to_csv()` validates the upload tree/workbook, computes the previous month's bounds, checks `CSV/Exports/ClarityLog.csv`, obtains monitor metadata, then makes one organization workflow per aggregation period (`R/Download_Clarity.R:107-205`). Organization retrieval POSTs `/v2/report-requests`, polls `/v2/report-requests/{reportId}`, and downloads the first returned URL (`R/Download_HelperClarity.R:355-428`). The combined CSV is split by tracked datasource IDs and reference IDs; sensor and reference writers save monthly daily/hourly files; the entry point appends `COMPLETED` afterward.

Reference selection depends on `sourceId` starting with `R` plus an allowed `DatasourceID` from metadata (`R/Download_HelperClarity.R:326-336`). Missing sensor data become an error-shaped data frame. API failure can return a character sentinel `"EmptyData"`; polling exhaustion returns implicitly without an explicit timeout error. Those representations are not the normal measurement schema expected by downstream splitting/renaming.

`generate_clarity_instant_report()` combines current organization status, fetched prior-month hourly data, anomaly checks, archived CSV header/completeness checks, and monitor metadata into `Report_ClarityTemplate.Rmd` (`R/Report_GenerateClarity.R:121-350`). Status uses current wall-clock time even when a historical `current_date` is supplied (`:110-111`), which is a reproducibility question requiring an intended-use decision.

### PurpleAir acquisition and reporting

`save_purpleAir_to_csv()` computes previous-month timestamps with next-month-start end, reads the completion log and tracked sensors, requests history for each sensor at `average=1440` and `average=60`, and writes daily/hourly files (`R/Download_PurpleAir.R:93-172`). Requests are rate delayed; `purrr::possibly(..., otherwise=NULL)` converts individual acquisition errors into NULL. `save_aq_to_csv()` then writes an error CSV for NULL input. The overall workflow still appends `COMPLETED`, so a failed sensor download can make the month's ordinary rerun return immediately. This conflicts with the entry point's documentation that API failures stop the workflow (`R/Download_PurpleAir.R:38-41`).

History responses are decoded using the returned `fields` order, NULL cells become NA, rows are sorted descending, timestamps pass to `format_timestamp()`, and `sensor_index` is appended (`R/Download_HelperPurpleAir.R:43-96`). The provider's timestamp representation must be checked against the independent API contract; the generic formatter defaults to parsing ISO text, not explicitly Unix seconds.

`generate_purple_air_instant_report()` obtains multi-sensor status, evaluates online/RSSI/data-present fields, fetches prior-month hourly data, applies anomaly checks, examines archives, and renders `Report_PurpleAirTemplate.Rmd` (`R/Report_GeneratePurpleAir.R:130-326`). Both instant reports temporarily set and restore `RECORDS_ROOT_FOLDER` for metadata reads. They do not similarly set `UPLOAD_ROOT_FOLDER` before invoking their archive loaders.

### Monthly scientific analysis

`load_data_from_month_clarity()` loads daily/hourly sensor and reference CSV, discards files missing `datasourceId`, names lists using the first row's datasource ID, and returns Day/Hour/DayReference/HourReference/Info/ReferenceInfo/Date (`R/Analysis_CalculateMain.R:63-207`). `load_data_from_month_purpleAir()` extracts IDs from filenames, discards files lacking `time_stamp`, aliases PurpleAir value fields into the report schema, and returns PurpleAirDay/PurpleAirHour/PurpleAirInfo (`:267-378`).

`render_monthly_analysis_reports()` combines the lists through `duplicate_data()` and renders both analysis templates (`:443-495`). `duplicate_data()` forms combinations with/without PurpleAir, references, co-located sites, parks, and non-parks (`R/Analysis_HelperFunction.R:105-199`). `combine_and_sort()` orders data lists using the metadata's DeviceID, so identifier type, uniqueness, and full metadata/data correspondence are important upstream invariants (`:72-83`). No explicit join-cardinality or uniqueness validation was seen at that boundary.

Plot helpers convert UTC timestamps to fixed UTC-05 (`Etc/GMT+5`), then derive calendar dates/hour-of-day (`R/Analysis_HelperFunction.R:552-554,637-638,696-697,792-793`). Table generation filters values to `<=500` before counting/calculating quantiles (`:468-481`). Plot helpers use `ylim(0,60)` across PM2.5/NO2 pathways, which can omit observations and NO2 reference lines above 60 (`:595,658,734,822`). Those are observed transformations; scientific authorization for their thresholds and the appropriate time convention remain unresolved.

### Qualtrics QA loop and downstream state

Monthly template update copies the records workbook to `CSV/QATimeshift/CAMNMonitorTracking_YYYY-MM-01.xlsx`, builds matrix rows from sensor/personnel metadata, populates prior unresolved-monitor rows, updates questions, and logs completion (`R/Qualtrics_Monthly_UpdateTemplateSurvey.R:37-64,185-223`). Weekly template update similarly configures its designated question IDs. Monthly/weekly survey creation retrieves QSF, creates a survey, activates/publishes it, and logs its ID. Sending uses those logged IDs plus personnel to create mailing contacts and distribution requests. Reminder distribution depends on prior response retrieval.

Response retrieval delegates service export to `qualtRics::fetch_survey()` and question metadata extraction to `extract_colmap()`, then writes normalized response/description CSVs plus `RetrieveResponse`/`RetrieveQuestionDesc` log entries. Weekly retrieval sets Qualtrics environment variables in the current process (`R/Qualtrics_Weekly_RetrieveSurvey.R:98-106`); monthly retrieval calls the package's credential helper (`R/Qualtrics_Monthly_RetrieveSurvey.R:89-95`). Neither was invoked in this investigation.

Secondary helpers join hosts to monitors by site short code and turn question tags into per-device answers. Monthly concentration uses current `Sys.Date()` and helper-default roots even though it accepts `upload_root_folder` (`R/Qualtrics_Monthly_GenerateReport.R:28-74`). Monthly report generation writes a replacement `CSV/Imports/UnresolvedMonitor.csv` after consolidating answers and new flags (`:225-231`). That is consequential state persistence, not just PDF presentation. Both monthly and weekly report generation append `SendReport` even when `send_email=FALSE`; intended semantics of this action and subsequent retry suppression are unspecified (`R/Qualtrics_Monthly_GenerateReport.R:234-250`; weekly counterpart `:218-234`).

## File and schema boundaries

| Artifact / structure | Observed schema and consumers |
| --- | --- |
| `CAMNMonitorTracking.xlsx`, MonitorStatus | Setup/check require Label, Type, Hardware ID, API ID, Dashboard/API Organization ID, Location Short Code, Deployed Site Location, Data Sharing Setting, Owner (`R/setupFolderStructure.R:202,271`); metadata/acquisition/report/Qualtrics readers consume it |
| Same workbook, ReferenceSiteData | Datasource ID, Site Name, Short Code, Collect PM2.5, Collect NO2 (`:212,272`); used for reference selection, co-location, scientific report grouping |
| Same workbook, SitesAndHosts | Long Name of Location, Dashboard/Map Location Name, Short Code, Host Contact Person, Host Title, Email, Cellphone (`:273`); Qualtrics personnel mapping reads monthly snapshots |
| Clarity/PurpleAir logs | OriginDate, Complete (`:46-47`); suppress repeated monthly acquisition |
| Qualtrics monthly/weekly logs | OriginDate, Action, SaveData (`:48,50`); survey IDs, response filenames, report workflow gates |
| Qualtrics update log | OriginDate, Action (`:49`); tracks template changes |
| MainPersonnel CSV | FirstName, LastName, Email, Role (`:51`); recipient/role selection |
| Monthly/WeeklyUpdateQuestion CSV | QuestionID, SensorType, QuestionTag, QuestionColumnName, NotNormalAnswer (`:52-53`); payload configuration and report/answer interpretation |
| UnresolvedMonitor CSV | OriginDate, DeviceID, SiteName, Reason, Resolved (`:54`); monthly carry-forward questions and replacement state |
| Clarity monthly CSV | datasourceId/sourceId/sourceType/outputFrequency/startOfPeriod/endOfPeriod/location plus daily or hourly `.value`/`.raw` pollutant/internal-temperature/humidity fields; report expected headers at `R/Report_GenerateClarity.R:257-267` |
| PurpleAir monthly CSV | time_stamp, requested temperature/humidity/PM2.5 variants, sensor_index; filename encodes sensor ID/owner/site/aggregation (`R/Download_HelperPurpleAir.R:223-270`) |
| Monthly analysis lists | DeviceID-keyed daily/hourly lists plus metadata and target month; combinations depend on identifier correspondence |

## Suspected defects and conflicts for the central findings register

All entries below are static evidence or specification questions; none is a reproduced runtime failure.

1. **Workbook header case disagrees across its producer and readers.** Setup requires `Data Sharing Setting`, `Location Short Code`, `Short Code`, and `Host Contact Person` (`R/setupFolderStructure.R:202,271-273`). The Qualtrics metadata branch uses `Data sharing setting` (`R/Helper_File.R:129`); snapshot monitor reader uses `Location short code` and `Data sharing setting` (`R/Qualtrics_Helper_Secondary.R:518,524`); personnel reader uses `Host contact person` and `Short code` (`:71`). Snapshot copying does not rename headers (`R/Qualtrics_Monthly_UpdateTemplateSurvey.R:56`). These pathways appear incompatible with the canonical setup schema.
2. **Unresolved records can be discarded by an empty new category.** `add_unresolved_rows()` returns NULL when a category has no matches (`R/Qualtrics_Helper_Secondary.R:425-438`, particularly `:427`). Its caller overwrites `unresolvedList` for six successive categories (`:441-447`). A later empty category can replace previously accumulated records with NULL. Monthly report generation writes that result back to the persistent CSV (`R/Qualtrics_Monthly_GenerateReport.R:225-231`).
3. **Explicit folder arguments are not propagated consistently.** Download entry points validate `records_folder`, then metadata readers instead use `RECORDS_ROOT_FOLDER` (`R/Download_Clarity.R:125,166`; `R/Download_PurpleAir.R:86,115`; `R/Helper_File.R:76,206`). Instant-report entry points handle records-root override but archive loaders still use `UPLOAD_ROOT_FOLDER` (`R/Report_GenerateClarity.R:256`; `R/Report_GeneratePurpleAir.R:244`; `R/Helper_File.R:266,364`). Monthly Qualtrics concentration also uses helpers' default roots despite accepting a root argument. An explicit parameter differing from the process environment can mix data sources or fail.
4. **PurpleAir partial acquisition can be marked complete.** Errors are converted to NULL, NULL is written as an error CSV, and the month is logged COMPLETED (`R/Download_PurpleAir.R:128-165,168-172`; `R/Download_HelperPurpleAir.R:264-267`). This contradicts documented stop-on-API-failure behavior and can suppress ordinary retry.
5. **Some dependencies appear available only if users attach packages.** NAMESPACE imports only `%>%`. Report code calls unqualified `cur_column()` (`R/Report_GenerateClarity.R:248`, `R/Report_GeneratePurpleAir.R:236`); several workflows use unqualified `days()`/`months()`. Runtime behavior must be checked in an isolated package namespace rather than a session with `library(tidyverse)`/`library(lubridate)`. The unqualified `%||%` in `R/Helper_File.R:280,284,304` is present in this machine's R 4.4.2 base environment (root investigation evidence: `verification/BASE_SYMBOLS.txt`), so it is not a missing operator on that runtime; compatibility with the supported minimum R version remains unresolved because DESCRIPTION states no R version bound.
6. **PurpleAir ID contracts disagree.** Metadata accepts any all-digit ID with at least five digits (`R/Helper_File.R:113`), while archive and analysis filename parsing requires exactly six digits (`:280,284,304`; `R/Analysis_CalculateMain.R:294,334`). Valid metadata IDs outside that length can lose association downstream. The provider's actual identifier contract remains to be established independently.
7. **Clarity last-hour anomaly checking appears inconsistent with its caller.** Instant report passes the prior month's inclusive last second (`R/Report_GenerateClarity.R:113-119,232-235`), but anomaly helper subtracts an hour and floors the end (`R/Report_HelperClarity.R:132-136`). For a 23:59:59 end, the last expected grid hour becomes 22:00, excluding 23:00. End-boundary convention must be reconciled with API and scientific requirements.
8. **Clarity humidity field naming bypasses the documented humidity threshold.** The report passes `relHumidInternal1HourMean.raw` (`R/Report_GenerateClarity.R:235`); helper detects humidity with `grepl("humidity", valueName)` and otherwise selects fallback 100 (`R/Report_HelperClarity.R:103,106-112`). The humidity threshold argument defaults to 101 (`:80`) and appears unused for this actual field name.
9. **Scientific presentation policy needs authority.** `GetAnnotateInfoForScatterplot("PM25")` labels 35 micrograms/m3 as an "Hourly standard" (`R/Analysis_HelperFunction.R:267-270`); independent regulatory/scientific documentation must resolve the averaging period. Values above 500 are removed from tables; plots clip to 0-60; fixed UTC-05 is used instead of a named civil timezone. Do not invent a justification for these choices from the code itself.
10. **Clarity incomplete/partitioned report responses need contract review.** Only `urls[[1]]` is fetched, failure returns a string sentinel, polling exhaustion has no explicit failure value, and reference CSV filename construction accesses `tb` before its NULL guard (`R/Download_HelperClarity.R:101-110,249-264,418-426`). Whether multi-URL data loss can occur depends on the provider contract. Failure-shape incompatibility is directly visible across modules.
11. **Report rendering assumes repository-relative templates.** Defaults point into `data-raw/`, whose availability depends on package installation/build configuration and current working directory (`R/Analysis_CalculateMain.R:445-446`; instant/Qualtrics report defaults). An installed-package workflow requires separate examination of `.Rbuildignore` and bundled artifacts.
12. **Completeness and anomaly definitions remain unspecified scientifically.** Completeness uses non-NA row count against expected hours without deduplicating or restricting timestamps (`R/Report_HelperClarity.R:288-303`; PurpleAir counterpart `:330-345`). Duplicates can offset missing hours. Prolonged-run detection spans first/last timestamps without checking continuity, and trend percentages divide by row count including the first no-difference row (`R/Report_HelperClarity.R:143-210`; PurpleAir counterpart `:144-211`). These may disagree with intended QA definitions; authoritative policies and independent expectations are still needed.

## Limits and unresolved interface questions

- Which workbook schema/header capitalization is authoritative: canonical setup, current workbook templates, or historic Qualtrics snapshots?
- Are sensor/reference daily aggregations UTC-based, local standard-time-based, or local civil-time-based? How should API end bounds and last-hour availability align?
- Are unusual/negative/high measurements flagged, excluded, or preserved for later QA? The source alone cannot authorize censoring.
- What are the units of Clarity internal temperature, NO2, and raw/calibrated PM2.5, and which PurpleAir PM2.5 variant represents an approved correction?
- Are multiple analyst submissions allowed per month, and how are conflicting answers or multiple response rows consolidated?
- Does `SendReport` mean rendered or actually emailed, and should a later send be possible after rendering with `send_email=FALSE`?
- What are the service contracts for response pagination, multiple Clarity CSV URLs, retries/timeouts, and partial failures? Endpoint strings and fixtures alone are supporting evidence.
- No confirmed downstream package/application repository was inspected as part of this source subtask. In-repository consumers are acquisition workflows, QA reports, analysis templates, survey automation, and optional email recipients. README/vignettes/helper scripts/history are investigated separately in the repository report.

The next protocol step should resolve intended behavior from authoritative documents and contracts before deriving test expectations. This source map does not establish those expectations or verify production correctness.
