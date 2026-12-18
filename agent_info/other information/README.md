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

**Current testing handoff.** Weekly Qualtrics is the next suite, followed by instant reports and analysis. Start with a fresh offline baseline and complete helper tests before workflow integration. The December 13 decision moved weekly next. The user has since confirmed ordinary live downloads and monthly Qualtrics operations in their setup. The monthly handoff tracks the remaining case reruns and empty-response checks. [TEST-GEN-901](../testing/README.md#test-gen-901) · [INFO-WQL-001](#info-wql-001) · [INFO-MQL-001](#info-mql-001) · [VER-DNL-307](../verification/README.md#ver-dnl-307) · [VER-MQL-336](../verification/README.md#ver-mql-336)

### INFO-GEN-003

**Legacy sources and exact run evidence.** The predecessor files are available at commit `37204127bbc663f1afafcf95dc44ad990ad8127f`. The working registries retain expectations, results, decisions and provenance. Exact historical logs, mutation scripts, one-off R probes and CSV traceability snapshots remain retrievable by the original path. The old testing policy was at `AGENT.md` and `TESTING_PROTOCOL.md`; plans and their CSVs were under `test-plan/`; requirements, findings, the decision log, source investigations and execution evidence were under `verification/`. Paths named as provenance in a registry refer to this commit.

```powershell
git ls-tree -r --name-only 37204127bbc663f1afafcf95dc44ad990ad8127f -- test-plan verification
git show '37204127bbc663f1afafcf95dc44ad990ad8127f:verification/TEST_SUITE/RESULTS.md'
```

Use the current registries for test plans and status. Reuse the runner instructions and existing test files for new evidence. [TEST-GEN-901](../testing/README.md#test-gen-901)

### INFO-GEN-004

**SOP revision policy.** For each SOP revision, create a new numbered document in `human_doc/`. Update its revision number and date and summarize changes in the new revision. Preserve earlier versions. [DOC-GEN-001](../documentation/README.md#doc-gen-001)

## download

### INFO-DNL-001

**Download handoff.** The user confirmed that live Clarity and PurpleAir downloads work. The offline download suite covers calendar windows, provider payloads, archive contents, status/history parsing, and failure and partial completion behavior. The source handoff was saved at `c18f0a6`. Commit `f5980bc` brought in replacement Clarity POST fixtures `6b103d`, `885893`, `946c0d`, and `a502aa` and the matching polling fixtures used by the regression. The automation decision applies after requests finish. [VER-DNL-301](../verification/README.md#ver-dnl-301) · [VER-DNL-303](../verification/README.md#ver-dnl-303) · [VER-DNL-304](../verification/README.md#ver-dnl-304) · [VER-DNL-307](../verification/README.md#ver-dnl-307) · [REQ-DNL-003](../requirements/README.md#req-dnl-003) · [REQ-DNL-103](../requirements/README.md#req-dnl-103)

## monthly_qualtrics

### INFO-MQL-001

**Monthly handoff.** The user confirmed normal live monthly API operation in their setup, covering the existing creation, distribution and retrieval path at workflow level. The live no-response export and the scheduler's response-availability check remain open. The historical unit scan at `f53b16c` recorded 45 selected cases and 175 passing assertions. `b3116fa` contains the earlier integration and acceptance evidence. The last two acceptance cases ran against `cd758fb` plus worktree cases. Current integration reruns and mutations still follow the per-case procedure. These include creation after the updated gate and publication logic, issue carry-forward after the tracker assertion changed, and a default-host check in the template replay. [TEST-MQL-990](../testing/README.md#test-mql-990) · [TEST-MQL-223](../testing/README.md#test-mql-223) · [TEST-MQL-244](../testing/README.md#test-mql-244) · [VER-MQL-304](../verification/README.md#ver-mql-304) · [VER-MQL-336](../verification/README.md#ver-mql-336) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208)

## weekly_qualtrics

### INFO-WQL-001

**Weekly handoff.** Review template update, creation, sending, reminders, retrieval and report entry points. Retain host, root and report-send regressions. Establish weekly recipients, link type, expiry, timing, prerequisites and report-input rules before assertions. Use multiple recipients in the latest-response case, exercise an empty re-fetch with both prior CSVs and the weekly log seeded, and check caller-owned credentials on success and failure. Apply weekly authority when reusing the monthly Qualtrics and SMTP2GO fixtures. [DOC-WQL-002](../documentation/README.md#doc-wql-002) · [TEST-WQL-110](../testing/README.md#test-wql-110) · [TEST-WQL-111](../testing/README.md#test-wql-111) · [REQ-WQL-409](../requirements/README.md#req-wql-409) · [VER-WQL-301](../verification/README.md#ver-wql-301)

## analysis_report

### INFO-ANL-001

**Analysis handoff.** Follow the selected report clock for grouping and presentation and the UTC download calendar for source archives. Start with helper cases before the archive-to-PDF integration case. [REQ-GEN-213](../requirements/README.md#req-gen-213) · [TEST-ANL-013](../testing/README.md#test-anl-013) · [TEST-ANL-109](../testing/README.md#test-anl-109)

## instant_report

### INFO-INR-001

**Instant Report handoff.** Offline verification is complete through [TEST-INR-812](../testing/README.md#test-inr-812). The suite connects archive completeness and provider anomaly helpers to the report tables and PDFs. It covers the selected report timezone for queries and presentation, the UTC archive calendar, archive headers and samples, date and archive guards, and the default PDF path. Both Clarity layout replays passed. The final regression selection, package-check comparison, coverage, and mutation results are in [VER-INR-030](../verification/README.md#ver-inr-030). [Instant Report cases](../testing/README.md#instant_report) · [Clarity PDF](../verification/README.md#ver-inr-027) · [PurpleAir PDF](../verification/README.md#ver-inr-028)

The user requires approval before starting each integration case and a decision on bugs, findings, or inconsistencies. Give the relevant code, examples, and context for each review. [Instant Report test protocol](../testing/README.md#instant_report)

## miscellaneous

### INFO-MSC-001

**Repository history used for investigation.** The December 10 scan found `main` at `c88ccba` and investigated the expanded `dev` branch. `b8e4a59` introduced the two-root configuration, `4f8a9bb` the dynamic reference shortcodes, `2616df8` the analysis refactor, `4126718`, `8c9dea9`, `3c9ba94` and `4344fca` the download replays, `4be8c1a` the package rename, and `5a68792` the Qualtrics API parameter normalization. History explains design choices and gives provenance. Standalone requirements and recorded decisions establish expected behavior. [DOC-GEN-001](../documentation/README.md#doc-gen-001) · [INFO-GEN-003](#info-gen-003)
