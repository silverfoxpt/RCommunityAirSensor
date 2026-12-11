# Step 1: repository investigation

Date: 2026-12-10, America/New_York. Requested scope: section 1 of `TESTING_PROTOCOL.md` only. This is an investigation of evidence and interfaces, not a completed scientific verification or execution of steps 2-13.

## Baseline and instructions

`AGENT.md` requires independent scientific evidence, preservation of verification artifacts, explicit uncertainty, and execution evidence before claiming verified behavior. The user additionally limited this task to the first protocol step. Accordingly, no new tests, production fixes, test runs, report rendering, service workflows, or mutations were performed. Read-only R metadata collection and parsing are recorded separately from functional tests.

The investigated working tree is `CoAirSensor` 0.1.0 on branch `dev`, HEAD `5a68792acb9af319679542cc443aa478f2139d5b`. At the start, `AGENT.md`, `TESTING_PROTOCOL.md`, `human_doc/`, and `packageHelperCode/SensorCountGraph.R` were already untracked. They were preserved. Local ignored files and generated documentation are distinguished from tracked release content.

Git initially refused access because the repository owner differs from the sandbox account. Read-only commands were repeated with the per-command option `-c safe.directory=D:/R/RCommunityAirSensor`; no global Git setting was changed.

## Investigation coverage

| Protocol step-1 topic | Evidence examined | Result and limit |
| --- | --- | --- |
| Source and exports | All 31 `R/*.R` files; `NAMESPACE`; targeted call chains and source references | Acquisition, setup, scientific/report, survey, and state workflows mapped in [SOURCE_WORKFLOWS.md](SOURCE_WORKFLOWS.md). One deprecated source file is empty. `exportPattern(".*")` gives a broad export surface; roxygen `@export` alone does not describe it. |
| Package documentation/specifications | `DESCRIPTION`, 143 Rd files inventoried, targeted Rd pages, roxygen, `_pkgdown.yml` | Mostly implementation-derived documentation; not an independent correctness oracle. Selected generated pages compared with current source. |
| README and vignettes | Entire `README.Rmd`; sole vignette `download-monthly-data.Rmd`; selected generated `docs/` pages | README remains scaffolding. Vignette demonstrates metadata setup, rather than the full archived-data QA its title/prose suggest. Stale generated pages retained. |
| Existing tests and fixtures | All six test files, test runner, 28 HTTP/data fixtures | 24 test blocks, including one arithmetic placeholder. Existing checks focus on time/file/email helpers and download structure. No test result is claimed. See [TESTS_CONFIGURATION_DATA.md](TESTS_CONFIGURATION_DATA.md). |
| Configuration and environment | DESCRIPTION dependencies, namespace/build/ignore/project/linter/pkgdown files; environment-variable names and their source usage | Private configuration values were not used for execution or copied to artifacts. All 42 declared dependency entries, 41 distinct names, are installed locally; this does not establish a reproducible clean installation. No lockfile found. |
| Database schemas/data structures | Setup/check functions, workbook XML structure, CSV headers, archive/list consumers, database-term search | No database backend/SQL schema found in the investigated paths. Actual persistence is Excel/CSV/report files, with schemas, fixed sheet ranges, and stateful action/completion logs. |
| External API specifications | Public primary documentation for Clarity v2, PurpleAir, Qualtrics v3, SMTP2GO v3 | [EXTERNAL_INTERFACES.md](EXTERNAL_INTERFACES.md) records URLs, retrieval date, contract facts, source comparisons, and unavailable pages. No authenticated API operation was made. |
| SOP/QAPP/scientific references | Both `human_doc` documents extracted and read: SOP v3 DOCX and 18-page JORS draft | [DOCUMENTATION_EVIDENCE.md](DOCUMENTATION_EVIDENCE.md) records hashes, paragraph/page references, extraction commands, disagreements and authority gaps. No standalone QAPP found. Figures, revisions/comments and some mathematical glyphs remain limitations. |
| Actual inputs/outputs | Packaged tracking workbook/CSV configuration, recorded API histories, Clarity CSVs, draft pilot descriptions | Recorded inputs are available. No independently validated golden results, generated report output, or populated production logs are bundled. Draft pilot results were not reproduced. |
| Downstream functions/packages/apps | Archive-to-analysis/report/Qualtrics chains, six R Markdown templates, helper scripts, qualtRics response export, optional email | Internal consumers traced below and in the source map. No separate downstream application/package checkout or approved deployment configuration was available. |
| CI/CD | Hidden-file inventory and tracked root tree; build and documentation configuration | No CI/CD workflow, container, Makefile or dependency lockfile found. pkgdown config is documentation tooling. CI results were not available. |
| Git history/design | Local history across available refs, recent commit messages/diffs, main/dev comparison | Rename and integration-test history reviewed below. Commit descriptions are supporting evidence, not independent requirements. No remote fetch was needed or performed. |

Generated site vendor bundles, repository metadata, private credential values, RStudio session data, and unrelated installed-package implementations were not exhaustively inspected. The scoped investigation is complete with these disclosed limits; it is not a claim of a line-by-line audit of every generated artifact.

## Dataflow and downstream consequences

```mermaid
flowchart TD
  Setup[Setup and environment-variable names] --> Workbook[Tracking workbook and import CSVs]
  Workbook --> Metadata[Sensor, reference, site and personnel metadata]
  Metadata --> Ingestion[Clarity and PurpleAir monthly ingestion]
  APIs[External sensor API contracts] --> Ingestion
  Ingestion --> Archive[Daily/hourly CSV archives and completion logs]
  Archive --> Analysis[Monthly analysis and combined reference data]
  Metadata --> Analysis
  Archive --> Instant[Instant QA reports]
  APIs --> Instant
  Metadata --> Instant
  Analysis --> Templates[Six R Markdown templates and PDFs]
  Instant --> Templates
  Metadata --> Surveys[Qualtrics weekly/monthly template and survey lifecycle]
  Surveys --> Responses[Response exports, question maps and action logs]
  Responses --> QA[QA reports and unresolved-monitor carry-forward]
  QA --> Surveys
  QA --> Templates
  Templates --> Email[Optional SMTP2GO email]
```

Several boundaries are consequential: workbook spelling controls sensor selection and host association; timestamps and API field meanings control scientific aggregation; filenames and IDs control archive association; completion logs suppress reruns; unresolved-monitor CSV replacement controls future follow-up. PDF generation is therefore also part of a state-changing workflow. Inspecting statistical helpers alone would miss these dependencies.

The package does not visibly implement an approved independent calibration equation. It consumes provider `.raw`/`.value` fields and maps PurpleAir `pm2.5_alt` into analysis fields labeled calibrated. The scientific meaning/equivalence of those fields needs an authoritative project decision; matching column names cannot establish comparability.

## History and design evidence

The local history contains 34 reachable commits across available refs, from September 2025 through June 2026. `main` points to `c88ccba7f21b798994dc8c9551258356725a8a7a` (initial R package, 2025-09-23); current work is on the substantially expanded `dev` branch. No assumption was made that `main` documents the current behavior.

- `b8e4a59` (2025-10-13) replaced `BOX_*` environment variables with `UPLOAD_ROOT_FOLDER`/`RECORDS_ROOT_FOLDER`. The current two-root model has a historical rationale, but explicit-argument propagation remains inconsistent.
- `4f8a9bb` (2025-10-23) introduced dynamic reference-shortcode lookup. Reference metadata affects classification and downstream comparisons.
- `2616df8` (2026-05-20) refactored analysis loaders/rendering; current report templates and loaders must be considered together.
- `4126718`, `8c9dea9`, `3c9ba94`, `4344fca` (June 2026) introduced Clarity/PurpleAir integration fixtures and tests. `4344fca` describes disabling rate delays under a testing flag and correcting month arithmetic. These explain test mechanisms without independently validating expected results.
- `4be8c1a` (2026-06-09) completed a rename to `CoAirSensor`. Orphan `testPackage` site pages can survive this rename and are not current interface authority.
- `5a68792` (2026-06-10) standardized Qualtrics API parameter names and added `base_url` arguments. The distribution wrapper still hardcodes a host, contradicting that configurable interface.

No formal ADR, release specification, NEWS/CHANGELOG source, approved threshold history, or requirement sign-off was found. Generated site build metadata dated July 2026 does not establish that all included pages are current.

## Findings and uncertainty

[FINDINGS.md](FINDINGS.md) is the central register. Highest-consequence static findings include loss of unresolved-monitor state, incompatible Qualtrics workbook headers, partial PurpleAir downloads being logged complete, inconsistent folder overrides, contradictory completeness/trend boundaries, and Clarity temperature-unit handling. Existing tests do not independently validate the scientific reporting paths.

The main unresolved decisions are the controlling approved SOP/QAPP, scientific units/calibration definitions, UTC versus fixed local standard time versus civil time/DST, completeness denominator/deduplication policy, anomaly thresholds and equality boundaries, and meanings of partial completion and report-sent log actions. No choice was silently made from the implementation.

## Execution evidence and next boundary

[EXECUTION_LOG.md](EXECUTION_LOG.md) records commands, results and initial command problems. All 31 source files parsed under R 4.4.2, exit 0; this only demonstrates syntactic parsing. R emitted four locale startup warnings and reported locale `C`. Installed versions are preserved in [INSTALLED_PACKAGES.csv](INSTALLED_PACKAGES.csv), declared dependency availability in [DEPENDENCIES.csv](DEPENDENCIES.csv), and runtime metadata in [ENVIRONMENT.txt](ENVIRONMENT.txt).

The next protocol step, if requested, is to establish expected behavior independently using the evidence gathered here and resolve or explicitly classify the open decisions. No tests have been designed or implemented, no baseline suite executed, and no production correctness has been verified during this step.
