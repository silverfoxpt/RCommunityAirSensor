# Other information

## general_instruction_and_info

### INFO-GEN-001

**Permanent tracking ID standard.** Use `TYPE-AREA-NNN` for every tracked object. The complete format is `^(TEST|DOC|VER|BUG|REQ|INFO)-(GEN|DNL|MQL|WQL|ANL|INR|MSC)-[0-9]{3}$`. Assign a three-digit number between `001` and `999`, unique within the type and area. Start with the next unused number after that area's highest assigned number. Check the registry before allocating an ID. Keep IDs stable when titles, statuses, sections or relationships change. Keep a retired record or a redirect to its successor and never recycle its ID. The area segment records the original assignment.

| Type | Registry |
| --- | --- |
| `TEST` | [testing](../testing/README.md) |
| `DOC` | [documentation](../documentation/README.md) |
| `VER` | [verification](../verification/README.md) |
| `BUG` | [known_bugs_and_findings](../known_bugs_and_findings/README.md) |
| `REQ` | [requirements](../requirements/README.md) |
| `INFO` | [other information](README.md) |

| Area | Section |
| --- | --- |
| `GEN` | `general_instruction_and_info` |
| `DNL` | `download` |
| `MQL` | `monthly_qualtrics` |
| `WQL` | `weekly_qualtrics` |
| `ANL` | `analysis_report` |
| `INR` | `instant_report` |
| `MSC` | `miscellaneous` |

Use an ID-only level-three heading such as `### BUG-MQL-201`, followed by a descriptive title, status or authority, and the entry's details. Link tracked objects using their exact IDs as link text. For example, [BUG-MQL-204](../known_bugs_and_findings/README.md#bug-mql-204) is covered by [TEST-MQL-244](../testing/README.md#test-mql-244). Use the other registry's relative path and lowercase heading anchor for cross-registry links. Source files, commands, and provider documents can still use their native names. Retain legacy IDs as historical aliases when they support retrieval or locating a test in source code. Use the current ID in new cross-references.

### INFO-GEN-002

**Current testing handoff.** The full offline suite passed after the archive-frequency fix, covering 225 cases and 1,712 assertions in 59 files. Both Qualtrics PDF cases ran. The earlier Clarity PDF replay covered a header-only hourly archive. The user previously confirmed ordinary live downloads and monthly Qualtrics operation in their setup. [VER-DNL-308](../verification/README.md#ver-dnl-308) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [INFO-WQL-001](#info-wql-001) · [INFO-MQL-001](#info-mql-001) · [VER-DNL-307](../verification/README.md#ver-dnl-307)

The package-check follow-up records the fixes and verification for the seven findings from the formatting run. [VER-GEN-310](../verification/README.md#ver-gen-310)

The portability follow-up records installed tests under CRAN settings, real PDF checks, and the Windows, macOS, and Linux CI matrix. [TEST-GEN-913](../testing/README.md#test-gen-913) · [VER-GEN-311](../verification/README.md#ver-gen-311)

The release follow-up verifies preservation of existing tracking workbooks, exclusion of local test configuration from source tarballs, and sanitization of bundled personnel files. [VER-GEN-312](../verification/README.md#ver-gen-312)

The next release check cleared the CRAN patch-level warning and both packaging notes. Verification on R 4.4.0 and R 4.6.2 supports the revised minimum. [VER-GEN-313](../verification/README.md#ver-gen-313)

The 0.1.0 handoff records the public interface and outstanding publication, live verification, and policy work. [INFO-GEN-005](#info-gen-005)

### INFO-GEN-003

**Legacy sources and exact run evidence.** The predecessor files are available at commit `37204127bbc663f1afafcf95dc44ad990ad8127f`. The working registries retain expectations, results, decisions and provenance. Exact historical logs, mutation scripts, one-off R probes and CSV traceability snapshots remain retrievable by the original path. The old testing policy was at `AGENT.md` and `TESTING_PROTOCOL.md`; plans and their CSVs were under `test-plan/`; requirements, findings, the decision log, source investigations and execution evidence were under `verification/`. Paths named as provenance in a registry refer to this commit.

```powershell
git ls-tree -r --name-only 37204127bbc663f1afafcf95dc44ad990ad8127f -- test-plan verification
git show '37204127bbc663f1afafcf95dc44ad990ad8127f:verification/TEST_SUITE/RESULTS.md'
```

Use the current registries for test plans and status. Reuse the runner instructions and existing test files for new evidence. [TEST-GEN-901](../testing/README.md#test-gen-901)

### INFO-GEN-004

**SOP revision policy.** For each SOP revision, create a new numbered document in `human_doc/`. Update its revision number and date and summarize changes in the new revision. Preserve earlier versions. [DOC-GEN-001](../documentation/README.md#doc-gen-001)

### INFO-GEN-005

**CoAirSensor 0.1.0 release handoff.** The package reference lists 26 workflow functions for setup, archives, reports, and Qualtrics. `NEWS.md` describes the initial release and the public interface. This handoff records the work that remains before distribution or wider operational use. [Release notes](../../NEWS.md) · [VER-GEN-314](../verification/README.md#ver-gen-314)

#### Release and distribution

- Run hosted checks on the release commit on Windows, macOS, and Linux, including the Linux job at R 4.4.0. The earlier hosted results covered `main` before these release changes. The `pre-release` baseline had no hosted run at the time of this review. [Workflow](../../.github/workflows/R-CMD-check.yaml)
- For CRAN, run `R CMD check --as-cran` with current R-devel on the final source tarball and record the results and first-submission note in `cran-comments.md`. Confirm the legal copyright holder named in the MIT stub and the redistribution provenance of bundled fixtures and figures. The maintainer can then submit the tarball and confirm CRAN's email. [CRAN submission checklist](https://cran.r-project.org/web/packages/submission_checklist.html) · [CRAN Repository Policy](https://cran.r-project.org/web/packages/policies.html)
- Publish the GitHub tag and release when the target commit is ready. GitHub Pages can be enabled if a public reference site is useful. For a JORS submission, archive the exact release with a persistent identifier and align the manuscript with the R minimum, current workflows, and citation. [GitHub releases](https://github.com/silverfoxpt/RCommunityAirSensor/releases) · [JORS submission guidelines](https://openresearchsoftware.metajnl.com/en/about/submissions)

#### Live verification

- **Weekly Qualtrics.** Run a controlled survey through template update, creation, publication, invitation, reminder, retrieval, and PDF generation. Confirm the selected snapshot and provider host, the recipients on each distribution, and retry behavior after an unsuccessful request. Include a week that crosses into a new month and an export before any host has replied. [VER-WQL-314](../verification/README.md#ver-wql-314) · [REQ-WQL-410](../requirements/README.md#req-wql-410)
- **Monthly Qualtrics.** The maintainer confirmed ordinary creation, distribution, and retrieval. The remaining live case is a sent survey before its analyst replies and the scheduler's availability check. Verify that this case leaves saved CSVs and retrieval log entries intact, that polling stops at the agreed deadline, and that a later response can be handled manually. [VER-MQL-336](../verification/README.md#ver-mql-336) · [REQ-MQL-404](../requirements/README.md#req-mql-404)
- **Email delivery.** Verify an SMTP2GO send from the intended configured account to a controlled inbox. Compare the delivered attachment with the generated PDF and check that the log uses its filename. The offline replays establish request formatting and provider acceptance handling. [REQ-GEN-020](../requirements/README.md#req-gen-020) · [VER-GEN-308](../verification/README.md#ver-gen-308)
- **Downloads and sensor reports.** Ordinary live Clarity and PurpleAir downloads were confirmed. The incomplete-download modes and report renders have offline evidence. A staging run with the deployment scheduler and representative project archives can verify those settings and the three report workflows together. Historical instant reports use live device status alongside saved measurements. [VER-DNL-307](../verification/README.md#ver-dnl-307) · [REQ-DNL-103](../requirements/README.md#req-dnl-103) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

#### Decisions and remaining limitations

- **Weekly operating policy.** Confirm the week boundary, roster, template-update prerequisite, link and expiry policy, and deadline. Decide what happens when nobody has replied. The reminder currently requires a saved response export, and a zero-row retrieval leaves earlier files untouched. [REQ-WQL-410](../requirements/README.md#req-wql-410) · [REQ-WQL-411](../requirements/README.md#req-wql-411) · [Reminder code](../../R/Qualtrics_Weekly_SendReminder.R)
- **Qualtrics recovery.** Decide how retrieval handles tied response times and malformed exports beyond zero rows. Agree on the recovery rule for partial provider writes, a failure between the two CSV or log writes, and concurrent jobs for one period. [REQ-MQL-404](../requirements/README.md#req-mql-404) · [Monthly retrieval](../../R/Qualtrics_Monthly_RetrieveSurvey.R) · [Weekly retrieval](../../R/Qualtrics_Weekly_RetrieveSurvey.R)
- **Download and archive recovery.** Define handling for malformed timestamps and misaligned provider fields, automatic retries, interrupted writes and concurrent runs, and multiple files from a provider. The approved Clarity behavior reads the first returned CSV and warns about extras. The approved `AUTO_ACCEPT` behavior can record `COMPLETED` even if every request failed. Schedulers that select it should also review failure messages and the saved files. Legacy archives need a rule for header-only files, mixed datasource IDs, and duplicate files for the same sensor, period, and frequency. [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-DNL-316](../requirements/README.md#req-dnl-316) · [REQ-DNL-406](../requirements/README.md#req-dnl-406) · [REQ-DNL-418](../requirements/README.md#req-dnl-418) · [BUG-DNL-007](../known_bugs_and_findings/README.md#bug-dnl-007)
- **Scientific and operational authority.** Decide how to compare provider calibration variants, treat negative and non-finite values and provisional flags, and define quantile interpolation and further QA classifications. The current completeness denominator is the full calendar month. A change for part-month deployments requires a scientific decision. Identify the controlling signed QAPP or effective SOP revision and document how downstream consumers should interpret outputs. [REQ-ANL-407](../requirements/README.md#req-anl-407) · [REQ-INR-317](../requirements/README.md#req-inr-317) · [REQ-MSC-001](../requirements/README.md#req-msc-001)

The tracked defects for empty weekly exports, selected-month invitation and reminder routing, and unanswered monthly issues have offline fixes. The remaining provider checks and policy decisions above are distinct from those historical defects. [BUG-WQL-106](../known_bugs_and_findings/README.md#bug-wql-106) · [BUG-WQL-108](../known_bugs_and_findings/README.md#bug-wql-108) · [BUG-MQL-215](../known_bugs_and_findings/README.md#bug-mql-215)

## download

### INFO-DNL-001

**Download handoff.** The user confirmed that live Clarity and PurpleAir downloads work. The offline download suite covers calendar windows, provider payloads, archive contents, status/history parsing, and failure and partial completion behavior. The source handoff was saved at `c18f0a6`. Commit `f5980bc` brought in replacement Clarity POST fixtures `6b103d`, `885893`, `946c0d`, and `a502aa` and the matching polling fixtures used by the regression. The automation decision applies after requests finish. [VER-DNL-301](../verification/README.md#ver-dnl-301) · [VER-DNL-303](../verification/README.md#ver-dnl-303) · [VER-DNL-304](../verification/README.md#ver-dnl-304) · [VER-DNL-307](../verification/README.md#ver-dnl-307) · [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-DNL-103](../requirements/README.md#req-dnl-103)

## monthly_qualtrics

### INFO-MQL-001

**Monthly handoff.** The full offline run passed creation with the template and publication gates, retrieval, issue carry-forward and rerun stability, PDF rendering, and matching send-log attachment filenames. The user previously confirmed live creation, distribution, and retrieval in their setup. The live no-response export and scheduler's response-availability check remain open. [VER-GEN-308](../verification/README.md#ver-gen-308) · [TEST-MQL-244](../testing/README.md#test-mql-244) · [BUG-MQL-215](../known_bugs_and_findings/README.md#bug-mql-215) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208)

## weekly_qualtrics

### INFO-WQL-001

**Weekly handoff.** Focused offline verification and the later unfiltered run passed. They cover template root selection, publication and invitation retry, reminder routing, retrieval, PDF generation, and mocked delivery. Later regressions verified selected-month invitation and reminder recipients, the future-date creation guard, and matching send-log attachment filenames. Weekly live provider checks and the policy questions in the requirements remain open. [VER-WQL-314](../verification/README.md#ver-wql-314) · [VER-GEN-308](../verification/README.md#ver-gen-308) · [BUG-WQL-108](../known_bugs_and_findings/README.md#bug-wql-108) · [BUG-WQL-109](../known_bugs_and_findings/README.md#bug-wql-109) · [REQ-WQL-410](../requirements/README.md#req-wql-410)

## analysis_report

### INFO-ANL-001

**Analysis Report handoff.** Offline verification is complete for the focused Analysis Report suite. It covers helpers, records-folder precedence and forwarding, report clock and month selection, output provisioning, archive-to-PDF replay and installed template fallback. [VER-ANL-029](../verification/README.md#ver-anl-029) records the final regression selection, package-check comparison, coverage and mutation results. The subsequent unfiltered suite and the archive-frequency regression passed. The analysis loaders select frequency from the filenames for Clarity sensors, Clarity reference stations, and PurpleAir. [VER-DNL-308](../verification/README.md#ver-dnl-308) · [Archive-to-PDF replay](../verification/README.md#ver-anl-026) · [Installed template replay](../verification/README.md#ver-anl-027) · [Open scientific comparability policy](../requirements/README.md#req-anl-407)

## instant_report

### INFO-INR-001

**Instant Report handoff.** Offline verification is complete through [TEST-INR-812](../testing/README.md#test-inr-812). The suite connects archive completeness and provider anomaly helpers to the report tables and PDFs. It covers the selected report timezone for queries and presentation, the UTC archive calendar, archive headers and samples, date and archive guards, and the default PDF path. Both Clarity layout replays passed. The final regression selection, package-check comparison, coverage, and mutation results are in [VER-INR-030](../verification/README.md#ver-inr-030). [Instant Report cases](../testing/README.md#instant_report) · [Clarity PDF](../verification/README.md#ver-inr-027) · [PurpleAir PDF](../verification/README.md#ver-inr-028)

Obtain approval before creating a new integration case. Present decisions on bugs, findings, or inconsistencies with the relevant code, example and context. [Instant Report test protocol](../testing/README.md#instant_report)

## miscellaneous

### INFO-MSC-001

**Repository history used for investigation.** The December 10 scan found `main` at `c88ccba` and investigated the expanded `dev` branch. `b8e4a59` introduced the two-root configuration, `4f8a9bb` the dynamic reference shortcodes, `2616df8` the analysis refactor, `4126718`, `8c9dea9`, `3c9ba94` and `4344fca` the download replays, `4be8c1a` the package rename, and `5a68792` the Qualtrics API parameter normalization. History explains design choices and gives provenance. Standalone requirements and recorded decisions establish expected behavior. [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [INFO-GEN-003](#info-gen-003)
