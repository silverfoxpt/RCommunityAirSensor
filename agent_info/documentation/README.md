# Documentation

This registry maps agent documentation to package interfaces and standalone source material. The December 10 source inspection, extracts and source-line ranges are retrievable under [INFO-GEN-003](<../other information/README.md#info-gen-003>).

## general_instruction_and_info

### DOC-GEN-001

**Authority and source inventory.** The project SOP records monthly procedures and their revisions. Revision 4 records anomaly thresholds and revision 5 adds PurpleAir index guidance. The manuscript describes methods, workflows and a pilot. The standalone version decision supersedes its suggested R 4.2.0 minimum. Generated R help inherits its claims from roxygen. The historical pkgdown tree included orphan `testPackage` pages after the rename. [REQ-GEN-117](../requirements/README.md#req-gen-117) · [REQ-MSC-001](../requirements/README.md#req-msc-001) · [INFO-GEN-004](<../other information/README.md#info-gen-004>) · [SOP v3](../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v3%20Full%20Automation%20.docx) · [SOP v4](../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v4%20Full%20Automation.docx) · [SOP v5](../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck%20-%20v5%20Full%20Automation.docx) · [Manuscript](../../human_doc/JORS_Paper_Draft_RCommunityAirSensor_ver3_3.pdf) · [Minimum R decision](../../human_doc/CoAirSensor%20minimum%20R%20version.txt)

The historical inspection extracted Word `word/document.xml` paragraphs, counting every `w:p`, and the 18-page PDF with `pdftotext -layout`. Source hashes, paragraph references and comparison tables are in `verification/DOCUMENTATION_EVIDENCE.md` at the archive commit. Some PDF glyphs were unreliable. Graphics, embedded objects and document revisions were outside the extraction. The manuscript's March 2026 pilot describes 23 Clarity and eight PurpleAir sensors, including a 29.9% battery case, a pollution-event outlier and relocated or private monitors. [INFO-GEN-003](<../other information/README.md#info-gen-003>)

Revision 6 corrects the default Instant Report folder in preparation step 3. [SOP v6](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v6 Full Automation.docx>) · [BUG-INR-017](../known_bugs_and_findings/README.md#bug-inr-017)

### DOC-GEN-002

**Setup and local schemas.** `RECORDS_ROOT_FOLDER` selects the source tracking workbook. `UPLOAD_ROOT_FOLDER` holds archives, logs, roster and question files, snapshots and outputs. Setup creates the workbook sheets and CSV headers. Monitor metadata includes device/API identifiers, organization, location, sharing and owner. The reference sheet carries datasource IDs, site shortcodes and collection flags. The hosts sheet maps shortcodes to contact details. These associations determine survey matrix rows and report joins. [REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-GEN-104](../requirements/README.md#req-gen-104) · [REQ-GEN-220](../requirements/README.md#req-gen-220) · [Setup helpers](../../R/setupFolderStructure.R) · [Metadata helpers](../../R/Helper_File.R)

Download logs use `OriginDate,Complete`. Qualtrics monthly and weekly logs use `OriginDate,Action,SaveData`. The update log uses `OriginDate,Action`. `MainPersonnel.csv` carries first and last name, email and role. Question lists carry `QuestionID,SensorType,QuestionTag,QuestionColumnName,NotNormalAnswer`. The issue tracker carries `OriginDate,DeviceID,SiteName,Reason,Resolved`. Six installed templates cover both Qualtrics formats, PM2.5 and NO₂ analysis, and the two instant reports. The optional `REPORT_TEMPLATE_FOLDER` provides overrides. The old source inspection referenced their former `data-raw/` paths. [REQ-GEN-018](../requirements/README.md#req-gen-018) · [Packaged imports](../../inst/extdata/CSV/Imports/) · [Packaged exports](../../inst/extdata/CSV/Exports/) · [Templates](../../inst/report-templates/)

### DOC-GEN-003

**SMTP2GO contract.** The December review used the provider's v3.0.4 send contract. Requests carry the API key header, a flat address array in `to`, and attachment `filename`, Base64 `fileblob` and `mimetype`. Response counts and processing errors appear under `data`. The recorded replays cover acceptance, partial rejection and a reply without confirmed success. [REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-119](../requirements/README.md#req-gen-119) · [VER-MQL-321](../verification/README.md#ver-mql-321) · [VER-MQL-322](../verification/README.md#ver-mql-322) · [SMTP2GO send](https://developers.smtp2go.com/reference/send-standard-email) · [Attachments](https://developers.smtp2go.com/docs/adding-attachments) · [Response examples](https://developers.smtp2go.com/docs/send-an-email#responses)

### DOC-GEN-004

**Package help and developer entry points.** Maintain package help in the roxygen comments in `R/` and generate the Rd topics in `man/`. Generate the top-level README from `README.Rmd`. It covers setup, archive and report paths, offline tests, and the live sandbox's Qualtrics and SMTP2GO stages. [README](../../README.md) · [Roxygen sources](../../R/) · [Package help](../../man/) · [TEST-GEN-903](../testing/README.md#test-gen-903)

## download

### DOC-DNL-001

**Scheduled monthly downloads.** `automatic_download` can be set per call. Jobs can set `AUTOMATIC_DOWNLOAD` in the process environment or `.Renviron`. When a run is incomplete, `AUTO_ACCEPT` saves available data and completes the month, `AUTO_REJECT` preserves existing files and retry eligibility, and interactive `MANUAL` asks which behavior to use. The standalone guide includes spellings, Windows clearing behavior and example calls. [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-DNL-103](../requirements/README.md#req-dnl-103) · [Automation guide](../../human_doc/Monthly_Download_Automation.md)

### DOC-DNL-002

**Archive workflow and configuration.** Both providers select the previous UTC calendar month, validate inputs, skip completed months and write daily and hourly files. Clarity groups requests by organization and splits monitor and reference data. PurpleAir fetches histories by sensor index. Live API variables are `CLARITYAPI` and `PURPLEAPI`. Clarity CSVs carry `datasourceId`, `sourceId`, `outputFrequency`, `startOfPeriod` and `endOfPeriod`. PurpleAir archive rows include `sensor_index`, `time_stamp` and requested fields. [REQ-DNL-305](../requirements/README.md#req-dnl-305) · [REQ-DNL-403](../requirements/README.md#req-dnl-403) · [BUG-DNL-025](../known_bugs_and_findings/README.md#bug-dnl-025) · [Download vignette](../../vignettes/download-monthly-data.Rmd) · [Clarity](../../R/Download_Clarity.R) · [PurpleAir](../../R/Download_PurpleAir.R)

The user confirmed live downloads work in their setup. The download vignette uses the bundled tracking workbook for executable metadata examples and shows live download commands in an unevaluated block. Automated HTTP replays use fixtures under `tests/testthat/fixtures`. [VER-DNL-307](../verification/README.md#ver-dnl-307) · [Download vignette](../../vignettes/download-monthly-data.Rmd)

### DOC-DNL-003

**Provider contracts reviewed in December 2026.** Clarity historical v2 uses asynchronous request, poll and file fetch, including the start and excluding the end. Reports can list multiple URLs. Clarity metrics distinguish hourly and daily fields, with PM in µg/m³, NO₂ in ppb, humidity in percent and internal temperature in Celsius. The data version notice recorded `v2026-11-10` as the default and scheduled legacy retirement for January 2027, with changes primarily involving rolling/NowCast fields. PurpleAir history supplies `fields` and `data`. Archive requests use 60- and 1,440-minute averages. PurpleAir internal temperature is Fahrenheit. Recorded fixture version `V1.2.0-1.1.45` is historical provenance. Full current schemas and rate limits were outside the review. [REQ-DNL-007](../requirements/README.md#req-dnl-007) · [REQ-DNL-316](../requirements/README.md#req-dnl-316) · [Clarity requests](https://api-docs.clarity.io/v2/measurements/report-request.html) · [Clarity metrics](https://api-docs.clarity.io/v2/measurements/metrics-dictionary.html) · [Clarity data versions](https://api-docs.clarity.io/v2/measurements/data-versions.html) · [PurpleAir downloads](https://community.purpleair.com/t/how-to-get-historical-sensor-data-step-by-step-using-the-data-download-tool/11934) · [PurpleAir fields](https://community.purpleair.com/t/api-fields-descriptions/4652)

## monthly_qualtrics

### DOC-MQL-001

**Hosted template and export names.** Keep `MonthlyUpdateQuestion.csv` aligned with question IDs and export tags, for example `QID1`, `PATQuestion1` and an exported matrix column `PATQuestion1_1`. `QID66`/`Unresolve` and `QID67`/`UnresolveNotes` carry follow-up resolution and notes. Use `DeviceID, DeviceType, Site` for monitor labels and `OriginDate, DeviceID, SiteName, Reason` for issue labels, with `YYYY-MM-DD` dates and no internal commas in values. Response columns match `qname` in the saved question map and `sub` identifies the matrix row. The guide has example CSVs and explains the warnings a valid mixed map can emit. [BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211) · [REQ-MQL-404](../requirements/README.md#req-mql-404) · [Template naming guide](../../human_doc/Qualtrics_Monthly_Template_Naming.md)

### DOC-MQL-002

**Cycle and files.** Template update snapshots the workbook in `CSV/QATimeshift/`. Creation imports the hosted QSF as a per-period survey and activates and publishes it. Retrieval saves responses and question metadata under `CSV/Qualtrics/Monthly/`. Reporting combines the snapshot, CSVs, matrix mappings and issue state. Each stage records its handoff in the applicable log. [REQ-MQL-209](../requirements/README.md#req-mql-209) · [REQ-MQL-208](../requirements/README.md#req-mql-208) · [Monthly updater](../../R/Qualtrics_Monthly_UpdateTemplateSurvey.R) · [Monthly report](../../R/Qualtrics_Monthly_GenerateReport.R)

The template updater and sender accept a `base_url` override. Monthly creation uses the shared helpers' USF defaults. Retrieval uses the key and host saved during package setup and loaded into the caller's session. Retrieval requires a `SendSurvey` entry even with an explicit survey ID. A new survey needs a submission before retrieval and reporting. The sandbox README describes the live calls and the pause for the analyst's response. Its detected Pandoc minimum matches the runner's 2.8 check. [Creation help](../../man/qualtrics_create_monthly_survey.Rd) · [Retrieval help](../../man/qualtrics_retrieve_monthly_response.Rd) · [Sandbox README](../../README.md#sandbox-for-developers-and-reviewers) · [VER-MQL-336](../verification/README.md#ver-mql-336)

### DOC-MQL-003

**Qualtrics contract and replay boundaries.** The December 12–13 review used datacenter routing, GET/PUT question envelopes with keyed matrix choices and answer order, QSF export and multipart import, activation and publication, mailing lists, contacts and distribution envelopes. QSF import sends `application/vnd.qualtrics.survey.qsf` and reads `result.id`. The creation workflow activates and publishes the imported ID. Distribution sends `recipients.mailingListId`. The user confirmed the normal monthly API workflow in their setup. The latest-response replay runs real `extract_colmap()` on a synthetic parsed response. The zero-row unit test stubs extraction to check that it is reached only on a valid retry. These cases intercept `fetch_survey()`, so provider polling and the no-response state are outside their evidence. [VER-MQL-336](../verification/README.md#ver-mql-336) · [VER-MQL-313](../verification/README.md#ver-mql-313) · [VER-MQL-317](../verification/README.md#ver-mql-317) · [TEST-MQL-291](../testing/README.md#test-mql-291) · [Datacenters](https://developer-docs.qualtrics.com/docs/public-api/instructions/base-url-and-datacenter-ids/) · [Question schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/get-questions-response/) · [QSF import](https://developer-docs.qualtrics.com/docs/public-api/surveys/import-survey/) · [Publication schema](https://developer-docs.qualtrics.com/docs/public-api/surveyDefinitions/schemas/create-survey-version-response/) · [Distribution schema](https://developer-docs.qualtrics.com/docs/public-api/distributions/schemas/createdistributionrequest/) · [Response export](https://developer-docs.qualtrics.com/docs/public-api/guides/common-tasks/survey-response-export-guide/) · [Client extraction](https://docs.ropensci.org/qualtRics/reference/extract_colmap.html)

### DOC-MQL-004

**Monthly Data QA PDF layout.** The bundled monthly template uses left-aligned tables with three-point cell padding and half-point separators. Column widths are allocated within a common page width. The tables keep identifier columns wide enough for their contents and wrap longer answers and notes. Submission, starred answer and resolution colors retain their existing meanings. [Monthly template](../../inst/report-templates/Qualtrics_Monthly_SurveyReportTemplate.Rmd) · [REQ-MQL-405](../requirements/README.md#req-mql-405) · [TEST-MQL-991](../testing/README.md#test-mql-991)

## weekly_qualtrics

### DOC-WQL-001

**Weekly flow.** The template updater changes its designated questions. Creation, sending, reminders, retrieval, and reporting select log entries by week. Retrieval saves the latest response per recipient and the matching question descriptions. The report joins those files to the workbook snapshot for the selected date's calendar month. Invitations and reminders currently default to the system date's snapshot. Weekly authority governs timing, recipients, expiry, and prerequisites. [REQ-WQL-410](../requirements/README.md#req-wql-410) · [REQ-WQL-409](../requirements/README.md#req-wql-409) · [BUG-WQL-108](../known_bugs_and_findings/README.md#bug-wql-108) · [Weekly updater](../../R/Qualtrics_Weekly_UpdateTemplateSurvey.R) · [Retrieval help](../../man/qualtrics_retrieve_weekly_response.Rd) · [Weekly report](../../R/Qualtrics_Weekly_GenerateReport.R)

### DOC-WQL-002

**Reusable API replays.** Exercise both hosts on matrix GET/PUT. Reuse the successful and HTTP 503 matrix envelopes, multipart QSF, activation/publication replies, successful and HTTP 500 distribution replies, parsed and empty exports, and SMTP2GO acceptance/rejection fixtures. Weekly requirements determine log prerequisites, response preservation, reminders and send gates. [DOC-MQL-003](#doc-mql-003) · [DOC-GEN-003](#doc-gen-003) · [REQ-MQL-210](../requirements/README.md#req-mql-210) · [TEST-WQL-111](../testing/README.md#test-wql-111) · [VER-WQL-301](../verification/README.md#ver-wql-301)

## analysis_report

### DOC-ANL-001

**Inputs and outputs.** Load daily and hourly archives and match readings by device ID to metadata sorted by site priority. Build series with and without PurpleAir, reference, co-located and park subsets. Render the PM2.5 and NO₂ reports under `CSV/Analysis-Report/YYYY-MM/` in the selected upload root for the data month in the report timezone. The renderer creates the base directory and month subfolder as needed. [REQ-ANL-201](../requirements/README.md#req-anl-201) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-ANL-313](../requirements/README.md#req-anl-313) · [REQ-ANL-408](../requirements/README.md#req-anl-408) · [Analysis renderer](../../R/Analysis_CalculateMain.R) · [Analysis helpers](../../R/Analysis_HelperFunction.R)

### DOC-ANL-002

**Scientific field meaning.** The analysis reports label 35 µg/m³ as a 24-hour PM2.5 EPA reference. The regulatory form covers more than an individual measurement. PurpleAir `pm2.5_alt` is identified by its documented ALT-CF3 estimate. Cross-provider equivalence among the PurpleAir estimate, Clarity `.value` and other fields remains an open policy question. [REQ-ANL-012](../requirements/README.md#req-anl-012) · [REQ-ANL-115](../requirements/README.md#req-anl-115) · [REQ-ANL-407](../requirements/README.md#req-anl-407) · [EPA NAAQS table](https://www.epa.gov/criteria-air-pollutants/naaqs-table) · [PurpleAir ALT method](https://community.purpleair.com/t/what-is-the-difference-between-cf-1-atm-and-alt/6442) · [Wallace et al.](https://doi.org/10.1016/j.atmosenv.2021.118432)

The PurpleAir analysis loader retains both source columns. Its raw PM2.5 column is `pm2_5ConcMass1HourMean.raw` for hourly rows and `pm2_5ConcMass24HourMean.raw` for daily rows. [REQ-ANL-409](../requirements/README.md#req-anl-409) · [Loader help](../../man/load_data_from_month_purpleAir.Rd)

## instant_report

### DOC-INR-001

**Instant QA flow.** Combine current provider status, previous-month hourly data, anomaly checks, archive checks and tracking metadata. Use the selected report timezone for queries and grouping and the UTC archive month for archive completeness. Historical reproducibility of current provider status remains an open question. [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-INR-010](../requirements/README.md#req-inr-010) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [Clarity report](../../R/Report_GenerateClarity.R) · [PurpleAir report](../../R/Report_GeneratePurpleAir.R)

### DOC-INR-002

**SOP and draft QA.** Review public sensors in the first week with deployment and maintenance context, inspect archive integrity and carry issues forward. PurpleAir confidence of at least 70% is high. Clarity's status uses signal bars and flags battery below 30% for charging. Analysts use anomaly flags in context. The draft describes duplicate and missing timestamps and prolonged flat runs. SOP v4 records the approved spike units and trend threshold. [DOC-GEN-001](#doc-gen-001) · [REQ-INR-005](../requirements/README.md#req-inr-005) · [REQ-INR-006](../requirements/README.md#req-inr-006) · [REQ-INR-011](../requirements/README.md#req-inr-011) · [REQ-INR-317](../requirements/README.md#req-inr-317)

### DOC-INR-003

**Clarity archive completeness table layout.** Section 3.1 displays the tracking Device ID and ShortCode beside the archive coverage fields. The bundled template sizes ID and Code from their content, then fits Time and the eight measurement columns into the remaining page width. The table keeps its green, yellow and red coverage colors. The PDF replay measures the distance from each code to the next cell's colored fill to detect clipping that text extraction alone can miss. [REQ-INR-319](../requirements/README.md#req-inr-319) · [TEST-INR-805](../testing/README.md#test-inr-805) · [VER-INR-016](../verification/README.md#ver-inr-016)

## miscellaneous

### DOC-MSC-001

**Repository investigation.** `REPOSITORY_INVESTIGATION.md` summarizes investigation scope and history. `SOURCE_WORKFLOWS.md` provides the historical per-file workflow and schema map. `TESTS_CONFIGURATION_DATA.md` catalogs fixtures, workbook/CSV fields, environment variable names and configuration effects. `EXTERNAL_INTERFACES.md` records provider contract dates, links, limitations and replays. All four files are available at the archive commit. [INFO-GEN-003](<../other information/README.md#info-gen-003>)
