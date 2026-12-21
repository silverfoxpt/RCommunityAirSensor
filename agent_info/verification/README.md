# Verification

[Agent information index](../README.md) · [Tests](../testing/README.md) · [Findings](../known_bugs_and_findings/README.md) · [Requirements](../requirements/README.md)

Results are scoped to the baseline, fixtures, and run described in each entry. Historical paths in `Provenance` refer to the commit and retrieval instructions in [INFO-GEN-003](<../other information/README.md#info-gen-003>). Test IDs identify cases. The historical traceability table retains the individual requirement, fixture, and run mappings.

## general_instruction_and_info

### VER-GEN-301

**Repository investigation and execution environment**

On 2026-12-10, initial inspection of `dev` at `5a68792` covered source and Git history, package metadata, templates, help, project documents, workbook schemas, fixture structure and public API references. The tracked diff was clean. R 4.4.2 on Windows UCRT parsed 31 source files and exited 0. The locale was `C`, timezone `America/New_York`, and startup emitted four `C.UTF-8` locale warnings. Local inventory matched all 42 Imports/Suggests entries (41 unique packages, `tibble` listed twice). Versions include testthat 3.2.3, httr2 1.1.2, httptest2 1.2.2, lubridate 1.9.4, qualtRics 3.2.0, and rmarkdown 2.31. Base `%||%` and `months()` were inspected without loading package code. Initial metadata quoting and stderr handling were corrected before the successful parse. The initial stage measured syntax and documentary evidence. Functional runs started after the user approved specific follow-ups.

For offline reproduction, start from a disposable copy of tracked package inputs under `DESCRIPTION`, `NAMESPACE`, `LICENSE`, `R`, `man`, `tests`, `inst`, and `data-raw` as applicable. Use [TEST-GEN-903](../testing/README.md#test-gen-903) with the recorded fixtures and synthetic credentials. On the recorded Windows environment the executable was outside PATH. For older runs the commands below refer to the historical script in the provenance, copied to the scratch directory.

```powershell
Rscript.exe --vanilla $scratchRunner $scratchSource $testFilter
R.exe CMD build --no-build-vignettes --no-manual $scratchSource
```

Omit the filter argument for the ordinary suite, subject to the monthly per-case procedure under [VER-MQL-304](#ver-mql-304). The runner uses `testthat::test_local(path = ..., reporter = "summary", stop_on_failure = TRUE)`. Published run counts below include assertions or cases as labeled. Mutations were applied to isolated copies and restoration was checked against SHA-256 where recorded. Provider responses were replayed or mocked. Provider compatibility and actual delivery require the separately recorded live checks.

**Provenance.** `verification/REPOSITORY_INVESTIGATION.md`, `verification/EXECUTION_LOG.md`, `verification/VERIFICATION_REPORT.md`, `verification/ENVIRONMENT.txt`, `verification/SOURCE_PARSE.txt`, `verification/BASE_SYMBOLS.txt`, `verification/INSTALLED_PACKAGES.csv`, `verification/DEPENDENCIES.csv`, warnings in `verification/{ENVIRONMENT,R_STARTUP,SYMBOL}_WARNINGS.txt`, `verification/F01/run_tests.R`, `verification/TRACEABILITY.csv`, and the analysis methods in `verification/{DOCUMENTATION_EVIDENCE,EXTERNAL_INTERFACES,SOURCE_WORKFLOWS,TESTS_CONFIGURATION_DATA}.md`.

### VER-GEN-004

**Explicit records folder and shared Qualtrics upload root**

[REQ-GEN-004](../requirements/README.md#req-gen-004) · [REQ-GEN-104](../requirements/README.md#req-gen-104)

[BUG-GEN-004](../known_bugs_and_findings/README.md#bug-gen-004) · [TEST-GEN-581](../testing/README.md#test-gen-581), [TEST-GEN-582](../testing/README.md#test-gen-582), [TEST-DNL-583](../testing/README.md#test-dnl-583), [TEST-DNL-584](../testing/README.md#test-dnl-584), [TEST-ANL-585](../testing/README.md#test-anl-585), [TEST-ANL-586](../testing/README.md#test-anl-586), [TEST-INR-587](../testing/README.md#test-inr-587), [TEST-DNL-588](../testing/README.md#test-dnl-588), [TEST-MQL-589](../testing/README.md#test-mql-589), [TEST-WQL-590](../testing/README.md#test-wql-590), [TEST-MQL-591](../testing/README.md#test-mql-591).

At `dcc6e167`, a two-workbook reproduction validated explicit root B but selected sensor `555001` from environment root A. After correction the same reproduction selected B's `555002`, and eight cases (44 assertions) passed. Eight isolated mutations detected dropped overrides or leaked environment state. The build and both recorded replays passed in the scratch copy. The ordinary before and after suites had the same two private-file setup errors later resolved by [VER-DNL-016](#ver-dnl-016). The original report tests stopped after the metadata boundary. A later check at `dd2bd86` reproduced diverging Qualtrics roots and verified explicit and omitted upload roots across the six public workflows alongside the workbook and gap regressions in [VER-GEN-020](#ver-gen-020) and [VER-INR-014](#ver-inr-014). The upload mutation read the weekly snapshot from the environment root while logging to the explicit root and was detected by [TEST-WQL-590](../testing/README.md#test-wql-590).

**Provenance.** `verification/F04/` contains the example, script, output, commands, before and after suites, eight mutation logs, hashes, and package/help checks. The later run is in `verification/review-fixes-*.log` and `verification/MUTATION_REPORT.md` under Workbook rows, upload roots, and hourly gaps.

### VER-GEN-009

**Setup persistence and SMTP sender**

[REQ-GEN-009](../requirements/README.md#req-gen-009) · [REQ-GEN-109](../requirements/README.md#req-gen-109)

[BUG-GEN-009](../known_bugs_and_findings/README.md#bug-gen-009) · [TEST-GEN-681](../testing/README.md#test-gen-681) through [TEST-GEN-686](../testing/README.md#test-gen-686).

At `fcd621e` the new tests reproduced discarded settings, absent prompts, and unsafe saves. Six cases (27 assertions) passed after the fix. Four mutations detected replacement after declining, omission of the sender, prompts for pre-existing generated settings, and missing concurrent-edit protection. The final suite and regenerated setup help passed. Setup used synthetic files and mocked provisioning.

**Provenance.** `verification/F09/` contains `show_setup_file_write.R`, example output, `run_mutations.R`, individual mutation logs, hashes, suite logs, and help checks.

### VER-GEN-015

**PurpleAir sensor indexes and calibrated citation**

[REQ-GEN-015](../requirements/README.md#req-gen-015) · [REQ-ANL-115](../requirements/README.md#req-anl-115)

[BUG-GEN-015](../known_bugs_and_findings/README.md#bug-gen-015) · [TEST-GEN-801](../testing/README.md#test-gen-801), [TEST-DNL-802](../testing/README.md#test-dnl-802), [TEST-INR-803](../testing/README.md#test-inr-803), [TEST-ANL-804](../testing/README.md#test-anl-804).

Three regressions failed at `31e9f3c` and passed after the fix (15 assertions). Synthetic workbook and archive data accepted four-, five-, and six-digit IDs and rejected seven digits. The instant report matched full IDs. Three mutations reproduced restrictive ID lengths or prefix matching. The full suite and three regenerated help topics passed. The SOP v5 check used `officer`; the prior v4 hash matched. Both analysis templates knitted, with the ALT-CF3 note and links in the calibrated section's HTML and LaTeX. That PDF attempt stopped at a local TinyTeX AppData path. Later full analysis PDF evidence is in [VER-ANL-021](#ver-anl-021).

**Provenance.** `verification/F15/` contains the ID probes and logs, `sop-v5-check.txt`, `check_sop_revision.R`, `alt-report-knit.log`, and `alt-report-render.log`.

### VER-GEN-017

**Fresh-session dependencies and minimum R**

[REQ-GEN-017](../requirements/README.md#req-gen-017) · [REQ-GEN-117](../requirements/README.md#req-gen-117)

[BUG-GEN-017](../known_bugs_and_findings/README.md#bug-gen-017) · [TEST-GEN-841](../testing/README.md#test-gen-841) through [TEST-GEN-846](../testing/README.md#test-gen-846).

The clean installed baseline reproduced unavailable month, CSV-writer, and formula bindings. With R started using `--vanilla --default-packages=NULL`, corrected installed probes verified one intercepted Qualtrics POST, all three archive filenames, and successful standard-library calls. Both instant templates returned the expected colors, and the monthly Qualtrics and both analytical templates knitted. The installed-function/chunk audit found zero unresolved calls, bare numeric `months()` calls, undeclared namespaces, or missing exports. At the user-selected minimum R 4.4.2, the dependency check covered 748 declarations across 138 runtime and 13 additional test/development dependencies, with no missing versions or conflicts. Corrected install, build, and full suite passed with existing warnings. The final scratch sources used tracked files after the first private-config-containing copies were discarded.

**Provenance.** `verification/F17/RESOLUTION.md` has the exact flags and invocations for `check_clean_session.R`, `check_report_dependencies.R`, `audit_dependencies.R`, `check_dependency_versions.R`, and `check_r_version_metadata.R`. Corresponding logs are in `verification/F17/`.

### VER-GEN-018

**Installed report templates and overrides**

[REQ-GEN-018](../requirements/README.md#req-gen-018)

[BUG-GEN-018](../known_bugs_and_findings/README.md#bug-gen-018) · [TEST-GEN-861](../testing/README.md#test-gen-861) through [TEST-GEN-864](../testing/README.md#test-gen-864), [TEST-ANL-865](../testing/README.md#test-anl-865).

At `1bc9fd9` all six installed defaults failed outside the checkout. The corrected installed package resolved all six and passed four regressions with 23 assertions. The override-disabling mutation was detected. The isolated install rendered both analysis templates through Pandoc. A custom PM2.5 template took precedence while NO2 fell back to its bundled file. Installed template inventory and hashes were preserved. The help checks and full source suite passed. For installed monthly PDF evidence see [VER-MQL-324](#ver-mql-324). For the later analysis destination and PDF checks see [VER-ANL-021](#ver-anl-021).

**Provenance.** `verification/F18/` contains build/install/help/suite logs, `check_installed_templates.R`, `check_bundled_render.R`, and `extract_pdf_text.mjs`. `verification/F18/RESOLUTION.md` specifies the scratch library and Pandoc arguments.

### VER-GEN-019

**SMTP2GO payloads and processing failures**

[REQ-GEN-019](../requirements/README.md#req-gen-019) · [REQ-GEN-119](../requirements/README.md#req-gen-119)

[BUG-GEN-019](../known_bugs_and_findings/README.md#bug-gen-019) · [TEST-GEN-881](../testing/README.md#test-gen-881), [TEST-GEN-882](../testing/README.md#test-gen-882), [TEST-GEN-883](../testing/README.md#test-gen-883).

Captured HTTP bodies from both actual helpers exposed scalar and nested recipients at `f39e3cf`. The corrected checks passed 19 assertions for single, multiple, and named recipients. A normalization mutation failed the JSON assertions. At `349d8ce`, synthetic HTTP 200 responses exposed missing processing errors. Scratch logs for both weekly and monthly reports confirmed that partial and complete rejection preserved logs and full acceptance appended `SendReport`. The corrected helper suite passed 23 assertions, and two isolated mutations omitting failure count or details were detected. Full suites, builds, and updated helper help passed as recorded.

**Provenance.** `verification/F19/` contains both reproducible probes, payload and processing outputs, mutation logs, and baseline and final runs.

### VER-GEN-020

**Email log, selected dates and workbook extent**

[REQ-GEN-020](../requirements/README.md#req-gen-020) · [REQ-GEN-120](../requirements/README.md#req-gen-120) · [REQ-GEN-220](../requirements/README.md#req-gen-220)

[BUG-GEN-020](../known_bugs_and_findings/README.md#bug-gen-020) · [TEST-MQL-901](../testing/README.md#test-mql-901) through [TEST-MQL-905](../testing/README.md#test-mql-905), [TEST-DNL-906](../testing/README.md#test-dnl-906), [TEST-GEN-907](../testing/README.md#test-gen-907), [TEST-ANL-908](../testing/README.md#test-anl-908), [TEST-GEN-909](../testing/README.md#test-gen-909), [TEST-GEN-910](../testing/README.md#test-gen-910).

At `3843cfd` the new scratch regressions reproduced logging on PDF-only runs and failure to reject unconfirmed sends. Both corrected cases passed (20 assertions). A zero-success mutation failed. Recorded checks exercised later successful email and duplicate suppression with local SMTP responses. At `c8f31cf`, five date regressions first exposed missing defaults and guards, then passed with the corrected full suite and build. A historical-report mutation that used today's workbook instead of the selected one was detected. Scratch logs, archived CSVs, a real workbook, and intercepted external calls checked date routing before external requests.

At `dd2bd86`, seven combined workbook, upload root and hourly-gap regressions passed after the fixes, including row 101 and a lone text ID at row 1101. Four isolated mutations were detected and restored by SHA-256 comparison, including the row cap and workbook type-inference limit. Full suite, 11 help checks, build and scratch install passed. The earlier comparison probe also recorded existing asterisk and Appendix B behavior.

**Provenance.** `verification/F20/`, `verification/review-fixes-*.log`, `verification/remaining-findings-probe.log`, `verification/check_remaining_findings.R`, and the corresponding sections in `verification/{EXECUTION_LOG,MUTATION_REPORT,VERIFICATION_REPORT}.md`.

### VER-GEN-302

**Baseline suite assertion fixes**

[BUG-GEN-106](../known_bugs_and_findings/README.md#bug-gen-106), [BUG-DNL-107](../known_bugs_and_findings/README.md#bug-dnl-107), [BUG-GEN-108](../known_bugs_and_findings/README.md#bug-gen-108), [BUG-DNL-109](../known_bugs_and_findings/README.md#bug-dnl-109), [BUG-DNL-111](../known_bugs_and_findings/README.md#bug-dnl-111), [BUG-DNL-112](../known_bugs_and_findings/README.md#bug-dnl-112).

The full baseline at `3eb42ed` passed with warnings. Strengthened checks for metadata association, credential timing, exact attachment bytes, and device/time/value replay associations passed. A scoped credential test also passed with dummy keys preloaded. The revised suite exposed six assertions across five regression cases on unchanged R source. Mutations repeating the first shortcode, replacing the attachment bytes, and changing one archived PurpleAir measurement each failed its intended assertion. The three copies were restored and hash-checked. Later corrections are recorded in [VER-DNL-301](#ver-dnl-301) and [VER-DNL-305](#ver-dnl-305).

**Provenance.** `verification/TEST_SUITE/{RESULTS.md,baseline.log,focused.log,full.log,configured-keys.log,mutations.log}` and `verification/MUTATION_REPORT.md` under Test suite assertion fixes.

### VER-GEN-303

**Full offline package suite after Analysis Report closeout.** On December 18, 2026, the unfiltered testthat run at `f9b0e09` passed **214 cases and 1,578 assertions across 54 files**, with zero failures, errors or skips. It recorded 62 warnings, including 35 ggplot2 deprecations, two plot notices about missing values, and 25 field-splitting warnings from Qualtrics cases. The monthly acceptance case rendered its May PDF with the local toolchain. The focused Analysis Report coverage and the standalone report replays have separate records. [VER-ANL-029](#ver-anl-029) · [VER-ANL-026](#ver-anl-026) · [VER-ANL-027](#ver-anl-027) · [VER-INR-030](#ver-inr-030)

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) without a file filter in a disposable source copy. Use a UTF-8 locale, local Pandoc and pdfLaTeX on `PATH`, and set `tinytex.install_packages = FALSE` and `tinytex.tlmgr.path` to the local `tlmgr`. The run used Windows R 4.6.2, testthat 3.3.2, dplyr 1.2.1, ggplot2 4.0.5, flextable 0.10.5, rmarkdown 2.32, mockery 0.4.5, httptest2 1.2.2, Pandoc 3.14, and TeX Live 2026 pdfTeX 1.40.29.

### VER-GEN-304

**Removal of obsolete Qualtrics retrieval arguments.** The repository caller scan found the old arguments only in the credential compatibility unit cases. The workflows and scripts already supplied only the remaining arguments. After removing the API key argument from both retrieval functions and the base URL argument from weekly retrieval, the [VER-MQL-337](#ver-mql-337) unit selection passed 27 cases and 118 assertions across six files with zero failures, errors, warnings or skips. Both regenerated help topics passed `tools::checkRd()`. The updated unit cases verify the signatures and caller-owned session settings. [TEST-MQL-992](../testing/README.md#test-mql-992) · [TEST-WQL-666](../testing/README.md#test-wql-666)

### VER-GEN-305

**Final unfiltered offline suite.** The December 18, 2026 run used a tracked-only copy of `ddbcee6`. All 222 cases and 1,663 assertions passed across 59 files, with zero failures, errors, or skips. The 62 warnings comprised 35 ggplot2 deprecations, two missing-value plot notices, and 25 Qualtrics field-splitting warnings. Both monthly and weekly Qualtrics PDF cases rendered. The monthly template update, creation, and issue carry-forward cases passed 20, 15, and 10 assertions respectively. [TEST-MQL-221](../testing/README.md#test-mql-221) · [TEST-MQL-223](../testing/README.md#test-mql-223) · [TEST-MQL-244](../testing/README.md#test-mql-244) · [TEST-WQL-668](../testing/README.md#test-wql-668)

Use [TEST-GEN-903](../testing/README.md#test-gen-903) without a file filter. The run used Windows R 4.6.2 with a UTF-8 locale, testthat 3.3.2, dplyr 1.2.1, ggplot2 4.0.5, flextable 0.10.5, rmarkdown 2.32, mockery 0.4.5, httptest2 1.2.2, Pandoc 3.14, local TeX Live 2026, and a JDK for `mailR`.

### VER-GEN-306

**Final review reproductions.** These probes used the same tracked source as [VER-GEN-305](#ver-gen-305), with synthetic XLSX and CSV inputs. Survey import, distribution, publication, report rendering and email were stubbed where needed. The report probes kept the actual CSV readers and log writers.

| Finding | Reproduction |
| --- | --- |
| [BUG-MQL-215](../known_bugs_and_findings/README.md#bug-mql-215) | Fix the date at May 18, 2026. Seed an unanswered March issue, an April issue answered `No`, and a starred May health answer. Generate the May report twice. Verify the March issue becomes `NA` then disappears and the May issue appears twice on the second run. |
| [BUG-WQL-108](../known_bugs_and_findings/README.md#bug-wql-108) | Use two workbook snapshots with distinct hosts for April and May. Fix the system date in May, seed the April survey and retrieval logs, and capture the mailing-list recipients from an April 16 invitation and reminder. Both select May's address. |
| [BUG-WQL-109](../known_bugs_and_findings/README.md#bug-wql-109) | Fix the system date at May 18 and call weekly creation with June 14 and a mock that confirms publication of the imported ID. Read the resulting `2026-06-14,CreateSurvey` row. |
| [BUG-DNL-114](../known_bugs_and_findings/README.md#bug-dnl-114) | Put one daily CSV per provider under an upload root with `Hourly` in its name. Read each monthly archive and compare the IDs in the daily and hourly lists. The same ID appears in both. |
| [BUG-INR-022](../known_bugs_and_findings/README.md#bug-inr-022) | Add one valid daily Clarity CSV and one header-only hourly CSV to an otherwise ordinary archive folder. The hourly list cannot be named from an empty first row. |
| [BUG-GEN-109](../known_bugs_and_findings/README.md#bug-gen-109) | Generate saved-input April reports using a renderer stub that creates the requested output path and an accepted email stub that records its attachment. Compare the basenames of the attachments with the two `SendReport` rows. Both differ. |

### VER-GEN-307

**Documentation build and package check.** Compared parsed source expressions with `ddbcee6` across all 34 files under `R/` and confirmed they match. Regenerated the Rd topics with roxygen2 and the README with R Markdown. The added topics cover 29 functions and two analysis cutoffs, bringing help coverage to all 175 non-hidden exports. `R CMD build --no-manual` built the source archive and vignette. `R CMD check --no-tests --no-examples --no-manual` passed the documentation, usage, cross-reference, and vignette checks. It reported zero errors, one existing warning for portable filenames under `human_doc/`, and four existing notes on hidden files, the license stub, imports, and visible bindings. The full source suite ran separately. [VER-GEN-305](#ver-gen-305) · [Prior package check](#ver-wql-313)

### VER-GEN-308

**Five approved final review fixes.** Ran the full offline suite on a disposable tracked source copy at `df7bf32` with the fixes and updated tests. Windows R 4.6.2, Pandoc 3.14 and TeX Live 2026 ran 223 cases and 1,680 assertions in 59 files, with zero failures, errors, or skips. The 65 warnings came from ggplot2 deprecations, plot values outside the scale, and the existing Qualtrics description splitting. Both Qualtrics PDF cases rendered. All seven regenerated help topics passed `tools::checkRd()`.

The original source reproduced all five failures under the updated regression cases. Isolated mutations also detected the listed behaviors. Each mutation ran in its own disposable source copy.

| Finding | Behavior checked | Detecting case |
| --- | --- | --- |
| [BUG-MQL-215](../known_bugs_and_findings/README.md#bug-mql-215) | Appending a May occurrence already in the tracker changes the CSV on the second May render. | [TEST-MQL-244](../testing/README.md#test-mql-244) |
| [BUG-WQL-108](../known_bugs_and_findings/README.md#bug-wql-108) | Omitting the selected date from the invitation lookup selects the May addresses. | [TEST-WQL-670](../testing/README.md#test-wql-670) |
| [BUG-WQL-109](../known_bugs_and_findings/README.md#bug-wql-109) | Omitting the date guard lets a future day reach the mocked creation requests. | [TEST-WQL-667](../testing/README.md#test-wql-667) |
| [BUG-INR-022](../known_bugs_and_findings/README.md#bug-inr-022) | Reading a sensor ID from an empty first row halts archive assessment. | [TEST-INR-807](../testing/README.md#test-inr-807) |
| [BUG-GEN-109](../known_bugs_and_findings/README.md#bug-gen-109) | A fixed weekly log name differs from the PDF attachment. | [TEST-MQL-901](../testing/README.md#test-mql-901) |

An additional Clarity PDF replay used the fixture and mocked provider responses from `TEST-INR-810.R` with a valid daily export and a two-column header-only hourly export. The rendered PDF showed `100.00 %` missing hourly timestamps and the Appendix B message about unavailable hourly readings. The user deferred [BUG-DNL-114](../known_bugs_and_findings/README.md#bug-dnl-114) for review.

### VER-GEN-309

**Formatting and full package verification.** On December 18, 2026, the baseline at `03c1111` and the formatting diff now recorded at `ee2f85b` were checked in disposable tracked copies. The parsed expressions and executable tokens matched in 110 R files, 74 R Markdown chunks, and six rendered README examples. Roxygen2 7.3.2 regenerated the analysis cutoff topic. Both offline runs passed 225 cases and 1,712 assertions across 59 files with 65 warnings and zero failures, errors, or skips. Both Qualtrics PDFs rendered. [TEST-GEN-903](../testing/README.md#test-gen-903) · [Formatting and lint records](../formatting/README.md)

The baseline used `rcmdcheck::rcmdcheck()` 1.4.0. The formatted copy used `pkgcheck::pkgcheck(goodpractice = TRUE, use_cache = FALSE)` 0.3.4, which ran the full package check. Both used Windows R 4.6.2, Pandoc 3.14, and TeX Live 2026 pdfTeX 1.40.29. Installation, examples, installed tests, and vignette rebuilds passed. The raw `R CMD check` logs both reported one error, three warnings, and four notes. The `pkgcheck` summary omitted the manual retry error shown in the raw check log.

| R CMD check section | Severity | Finding |
| --- | --- | --- |
| PDF version of manual without index | Error | [BUG-GEN-110](../known_bugs_and_findings/README.md#bug-gen-110) |
| PDF version of manual | Warning | [BUG-GEN-110](../known_bugs_and_findings/README.md#bug-gen-110) |
| Portable file names | Warning | [BUG-GEN-111](../known_bugs_and_findings/README.md#bug-gen-111) |
| Missing documentation entries | Warning | [BUG-GEN-112](../known_bugs_and_findings/README.md#bug-gen-112) |
| Hidden files and directories | Note | [BUG-GEN-113](../known_bugs_and_findings/README.md#bug-gen-113) |
| DESCRIPTION meta-information | Note | [BUG-GEN-114](../known_bugs_and_findings/README.md#bug-gen-114) |
| Dependencies in R code | Note | [BUG-GEN-115](../known_bugs_and_findings/README.md#bug-gen-115) |
| R code for possible problems | Note | [BUG-GEN-116](../known_bugs_and_findings/README.md#bug-gen-116) |

### VER-GEN-310

**Package check findings from December 18.** On December 19, 2026, roxygen2 7.3.2 regenerated the four help topics with ASCII directory trees and generated `archive_file_frequency.Rd`. All five topics passed `tools::checkRd()`. The source tarball contained the new help topic and MIT stub and excluded `human_doc/`, `.lintr.R`, the local cache, the full license text kept in the repository, and the eight removed placeholders. An installed-package smoke check verified the frequency helper, help lookup, license fields, and setup of all eight CSV directories under a fresh upload root. [BUG-GEN-110 through BUG-GEN-116](../known_bugs_and_findings/README.md#bug-gen-110)

The dependency audit covered package code, the bundled R Markdown templates, examples, tests, the vignette, and repository helper scripts. The report templates use `officer::fp_border()`, while PDF rendering uses `tinytex` through `rmarkdown`. The `geometry` YAML entries control LaTeX page layout. The static binding review matched 69 reported names to data columns and the magrittr placeholder and recorded them in `R/globals.R`.

With the same TeX Live 2026 configuration and `makeindex`, `R CMD Rd2pdf` reproduced the Unicode failures on the formatted baseline and built the corrected 131-page reference manual with an index. The focused monthly acceptance and weekly report suites rendered both Qualtrics PDFs.

`R CMD build` and an unfiltered `R CMD check` of the resulting tarball on Windows R 4.6.2 finished with `Status: OK` and zero errors, warnings, or notes. The installed test suite passed 1,712 assertions with 65 test warnings and zero failures or skips. Installation, examples, vignette rebuilds, the indexed PDF reference manual, and both Qualtrics report PDFs passed.

`pkgcheck::pkgcheck(goodpractice = TRUE, use_cache = FALSE)` 0.3.4 also ran against the corrected source. It used the previously downloaded public CRAN benchmark data. Its underlying `R CMD check` finished with `Status: OK`. The broader goodpractice report still lists lint, documentation, and metadata findings.

### VER-GEN-311

**Portable source and installed tests.** On December 20, 2026, the tracked baseline at `6c1efbf` passed 225 cases and 1,712 assertions in both the native UTF‑8 and `C` locales. Its installed CRAN check failed 13 request cases because `httpuv` was unavailable and failed the two PDF renders after switching TeX installations. The new Kathmandu test failed against the original month-boundary code. [BUG-GEN-117](../known_bugs_and_findings/README.md#bug-gen-117) · [BUG-GEN-118](../known_bugs_and_findings/README.md#bug-gen-118) · [BUG-GEN-119](../known_bugs_and_findings/README.md#bug-gen-119) · [BUG-GEN-120](../known_bugs_and_findings/README.md#bug-gen-120)

The patched source ran from a disposable checkout on Windows R 4.6.2 UCRT. It used testthat 3.3.2, httr2 1.3.0, lubridate 1.9.5, rmarkdown 2.32, Pandoc 3.14, and TeX Live 2026 pdfTeX 1.40.29. The two installed runs used the same tarball from `R CMD build --no-manual`.

| Run | Assertions passed | Test failures or errors | Skips | Test warnings |
| --- | ---: | ---: | ---: | ---: |
| Full source suite, native UTF‑8 and Pacific/Auckland | 1,791 | 0 | 0 | 65 |
| Installed `R CMD check --as-cran --no-manual`, `C` locale, Pacific/Auckland, `NOT_CRAN=false` | 1,758 | 0 | 2 | 59 |
| Installed `R CMD check --as-cran --no-manual`, native UTF‑8, UTC, `NOT_CRAN=true` | 1,791 | 0 | 0 | 65 |
| Four focused files with pdfLaTeX absent from `PATH` | 195 | 0 | 2 | 4 |

The full suite contains 227 cases in 59 files. The CRAN and missing-pdfLaTeX profiles each skipped the real monthly and weekly PDF cases. The PDF-enabled check rendered both reports and exercised mocked delivery from a weekly upload root with spaces. Both installed checks completed installation, examples, tests, and vignette rebuilds. Existing test warnings came from ggplot2 deprecations, plot scale limits, and Qualtrics field splitting. The CRAN profile reported one package-check warning for the approved R 4.4.2 patch-level minimum and two notes for the developer-only `packageHelperCode` directory and a long Rd example line. The CI profile reports the patch-level item as a note, yielding three notes and no package-check errors or warnings. Incoming and system-clock checks were disabled locally because repository and time services were inaccessible. [REQ-GEN-117](../requirements/README.md#req-gen-117) · [TEST-GEN-913](../testing/README.md#test-gen-913) · [R Internals check settings](https://cran.r-project.org/doc/manuals/R-ints.html#Tools)

**Regression evidence.** Choosing the later repeated midnight failed three assertions in [TEST-GEN-912](../testing/README.md#test-gen-912). Turning the SMTP2GO recipient list back into a character vector failed both plain and attached message assertions in [TEST-GEN-881](../testing/README.md#test-gen-881) and failed the request-builder payload assertion. Both mutations ran in disposable copies, which were restored and checked by hash. An installed POSIXct probe at 1985-12-31 18:30 UTC selected January 1 in Kathmandu and ended the December window at 00:15 local time. Covr 4.1.0 recorded 50 of 61 lines, 65 of 77 expressions, and 27 of 36 branches in `R/Helper_Time.R` across the focused helper and workflow-date files.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) for the source run, then run the built checks under both modes in the table. The dependency floors cover httr2's request inspectors, lubridate's explicit `roll_dst` rules, and testthat's stable namespace mocking. [httr2 release notes](https://httr2.r-lib.org/news/index.html#httr2-120) · [lubridate release notes](https://lubridate.tidyverse.org/news/index.html#version-190) · [testthat release notes](https://testthat.r-lib.org/news/index.html#testthat-320)

Local run evidence is under `cache/coair-portability-c2bd517a/`. The workflow YAML, runner matrix and source archive exclusions were validated locally. Hosted Linux, macOS, and R 4.4.2 jobs remain pending. [CI workflow](../../.github/workflows/R-CMD-check.yaml)

### VER-GEN-312

**Release setup and package contents.** On December 20, 2026, the extended setup regression ran against a disposable copy of `4ba8d41` and failed because the workbook hash changed. With the correction, the regression preserved the workbook byte for byte and its schema still validated. The focused setup, Qualtrics workflow files, Clarity and PurpleAir download, and file-helper tests passed. A probe created a file at the destination just before the exclusive copy and preserved its bytes. Changing the copy to allow overwrites in an isolated function copy made the probe detect replacement. [TEST-GEN-682](../testing/README.md#test-gen-682) · [BUG-GEN-121](../known_bugs_and_findings/README.md#bug-gen-121)

The source build used `R CMD build --no-manual` on Windows R 4.6.2 with testthat 3.3.2, openxlsx 4.2.9, fs 2.1.0 and Pandoc 3.14. Both configuration marker files were present in the build input and absent from the tarball. All nine vignettes were included. The two bundled personnel files matched the sanitized working files by hash. Workbook comparison preserved both sensor and reference sheets and the host-sheet location identifiers. The roster roles matched, example addresses used `example.test`, and the workbook contained no email links. Sensor examples and provider replay fixtures matched the baseline. [BUG-GEN-122](../known_bugs_and_findings/README.md#bug-gen-122) · [BUG-GEN-123](../known_bugs_and_findings/README.md#bug-gen-123)

The installed weekly contact reader and main roster reader loaded the sanitized fixtures. The built tarball passed installation, examples, installed tests, and vignette rebuilds under `R CMD check --as-cran --no-manual` with `NOT_CRAN=true`, UTC, UTF-8, and TeX Live 2026. The tests passed 1,793 assertions with 65 existing test warnings and zero failures or skips, including both Qualtrics PDF cases. The package check reported the existing R 4.4.2 patch-level warning and notes for the `packageHelperCode` directory and long Rd example line. Remote incoming and system-clock checks were disabled for this local run. [TEST-GEN-903](../testing/README.md#test-gen-903) · [VER-GEN-311](#ver-gen-311)

### VER-GEN-313

**CRAN check cleanup and minimum R verification.** On December 20, 2026, a tracked copy of `acf9ef5` with the release fixes produced a source tarball with R 4.6.2. The archive excluded `packageHelperCode/` and the two local configuration paths, and it contained all nine vignettes. The standard R dependency check, top-level file check, and Rd line-width check all passed. [BUG-GEN-124](../known_bugs_and_findings/README.md#bug-gen-124) · [BUG-GEN-125](../known_bugs_and_findings/README.md#bug-gen-125) · [BUG-GEN-126](../known_bugs_and_findings/README.md#bug-gen-126)

The same tarball ran on Windows R 4.6.2 and R 4.4.0 UCRT with `R CMD check --as-cran --no-manual` and `NOT_CRAN=true`. Both installed suites passed 1,793 assertions with zero failures or skips, including both Qualtrics PDF cases. The test runners logged 65 warnings on R 4.6.2 and 70 on R 4.4.0. The R 4.6.2 package check ended with `Status: OK`. The initial R 4.4.0 run warned that it could not find qpdf. A supplemental check with qpdf 11.9.1 on the same tarball used `--no-tests` after the suite had passed. Installation, examples, help, and vignette rebuilds passed. The older checker reported one note about the 27 non-default imports. [REQ-GEN-117](../requirements/README.md#req-gen-117) · [TEST-GEN-913](../testing/README.md#test-gen-913)

The R 4.4.0 run used the archived CRAN Windows installer extracted into a temporary runtime, with 106 packages from CRAN's R 4.4 binary repository in a separate library. Relevant versions were httr2 1.2.2, lubridate 1.9.5, testthat 3.3.2, and rmarkdown 2.31. Both PDF runs used Pandoc 3.14 and TeX Live 2026. The network-enabled R 4.6.2 incoming check used the same tarball and reported only the expected first-submission note. The updated GitHub workflow was validated locally and Posit lists the exact R 4.4.0 build for the Ubuntu runner. [CRAN R 4.4.0 archive](https://cran.r-project.org/bin/windows/base/old/4.4.0/) · [CRAN submission checklist](https://cran.r-project.org/web/packages/submission_checklist.html)

### VER-GEN-314

**Public exports and 0.1.0 documentation.** On December 20, 2026, the installed namespace from a disposable copy of `3f18010` plus the release edits exported exactly the 26 workflow functions listed in the reference. Each other help topic was marked internal. The screening and completeness tables in the revised guides matched the installed calculations on their synthetic data. The parsed expressions in all 35 R code files matched the baseline. [REQ-GEN-324](../requirements/README.md#req-gen-324) · [Release notes](../../NEWS.md)

Windows R 4.6.2 ran `R CMD check --as-cran --no-manual` with both Qualtrics PDF cases and finished with `Status: OK`. The suite passed 1,793 assertions with zero failures or skips and 65 test warnings. Windows R 4.4.0 passed 1,760 assertions with zero failures, the two expected PDF skips, and 64 test warnings. Its package check reported the existing note about the number of imports. Both checks installed the tarball, ran examples, and rebuilt the vignettes. After the editorial update to `NEWS.md`, the final tarball included the revised changelog and all nine vignettes. A packaging recheck of that tarball finished with `Status: OK`. [TEST-GEN-913](../testing/README.md#test-gen-913) · [VER-GEN-313](#ver-gen-313)

The rendered pkgdown reference index contained the 26 workflow links and their targets. The rendered NEWS page showed the revised text, and the changed vignettes contained their verified tables. The standalone pkgdown configuration check reported the unset canonical URL. Configure it when a deployment destination is selected. The supplied style supplement is stored verbatim under `agent_info/documentation/`. [Reference configuration](../../_pkgdown.yml) · [Style supplement](../documentation/R_DOCUMENTATION_STYLE_SUPPLEMENT.md)

### VER-GEN-315

**Final submission checklist for CoAirSensor 0.1.0.** On December 20, 2026, the maintainer reported completing the live checklist and deferred the remaining operating and release decisions. The release handoff records that decision and the separate offline evidence. [INFO-GEN-005](<../other information/README.md#info-gen-005>)

The preflight verified `@return` and `@examples` in the source, and nonempty return and example sections in the installed help source, for all 26 exports. Two internal completeness topics had roxygen parsing diagnostics. Their return descriptions now document each of the three strings with valid markup. The title is 55 characters, the description quotes service names and cites the PurpleAir method already referenced in the particulate matter report, and `Authors@R` and both MIT license files match the confirmed copyright holder. [DESCRIPTION](../../DESCRIPTION) · [CRAN checklist](https://cran.r-project.org/web/packages/submission_checklist.html) · [extrachecks](https://github.com/DavisVaughan/extrachecks)

The disposable source copy used `b18ca4a` plus the release checklist edits. `R CMD build --no-manual` produced an archive with nine built vignettes, the revised README and NEWS, the MIT license stub, the installed synthetic examples, and the synthetic download fixtures. The submission comments, local configuration files, and former captured fixtures and report images were excluded. The archive SHA-256 is `AD9DA3FCF1C51DE327BEA518F3ECE697FE039CEC1AAC26EBC60BDA38C933C2B3`. [Submission comments](../../cran-comments.md) · [Release notes](../../NEWS.md)

All checks ran on Windows. R 4.6.2 ran `R CMD check --as-cran --no-manual` and returned `Status: OK`. R 4.4.0 ran the same command and reported the existing note on 27 non-default imports. Remote incoming checks were disabled for those sandbox runs. R-devel r91121 ran `R CMD check --as-cran` with remote incoming checks and reported the expected new-submission note. The import count was informational on both newer builds. R-devel passed both manual checks. Its separate `R CMD Rd2pdf` run on the public help produced a PDF and reported missing link destinations for references to internal topics. The standalone PDF links are an open documentation follow-up.

R 4.6.2 and R-devel each passed 1,794 assertions with zero failures or skips and 65 test warnings. The minimum-version check passed 1,761 assertions with zero failures, 64 test warnings, and the two expected Qualtrics PDF skips under the CRAN test profile. All three checks rebuilt the vignettes. The optional profile without `Suggests` was outside these runs. macOS and Linux checks remain open for the selected release commit. [Submission comments](../../cran-comments.md)

### VER-GEN-316

**Restored report figures.** The maintainer confirmed that the report excerpts can retain actual measurements and results with identifying details removed. The four original PNGs were reviewed and restored. They omit or cover personnel and email details and omit, cover, or replace site and device identifiers. None contains embedded text or EXIF fields. The installed CSV examples and API replay data continue to use synthetic measurements.

Windows R 4.6.2 ran `R CMD build --no-manual` on the revised source. The archive contains all nine rendered vignettes and the four original PNGs. The built sensor reports, weekly survey, and monthly QA guides each contain their intended images. The archive SHA-256 is `990840A951458845D0C05D8F836F9C4D9ADBA775CF0EA5F3ED04291C207EBF26`. The full package checks in [VER-GEN-315](#ver-gen-315) cover the source archive before this documentation revision. [Vignette figures](../../vignettes/figures/) · [Submission comments](../../cran-comments.md)

## download

### VER-DNL-003

**Incomplete download diagnostics and confirmation**

[REQ-DNL-003](../requirements/README.md#req-dnl-003)

[BUG-DNL-003](../known_bugs_and_findings/README.md#bug-dnl-003) · [TEST-DNL-561](../testing/README.md#test-dnl-561) through [TEST-DNL-567](../testing/README.md#test-dnl-567).

At `3a0a2a53`, the earlier implementation first exposed an invalid namespace guard, then false completion, missing summary, and suppressed retries. Five corrected cases passed 41 assertions, and the recorded replay passed 23 with an isolated synthetic DCF and separate lubridate attachment. Four mutations detected a bypassed gate, discarded daily/hourly failures, and missing console output. The historical broader suite retained the two setup errors later resolved by [VER-DNL-016](#ver-dnl-016).

The later 2026-12-14 run at baseline `e6f0704` verified `Y` before writes, `N` and unattended declines, and skip behavior for completed months. PurpleAir retained 14 successful histories and logged after `Y`. Clarity retained two available hourly CSVs after `Y`, preserved archives and log after `N`, and logged an accepted all-failed month without CSVs. The 33-context offline run, build and both help checks passed. The run excluded four contexts with monthly Qualtrics integration cases. Reversed answer checks in each provider caused intended failures. See [VER-DNL-306](#ver-dnl-306) for subsequent mode checks.

**Provenance.** `verification/F03/` includes baseline, regressions, replay, docs, build, and mutation/hash records. Later commands/results appear in `verification/{MUTATION_REPORT,VERIFICATION_REPORT}.md` and `verification/TEST_SUITE/RESULTS.md` under incomplete-download confirmation.

### VER-DNL-007

**Clarity historical report diagnostics**

[REQ-DNL-007](../requirements/README.md#req-dnl-007)

[BUG-DNL-007](../known_bugs_and_findings/README.md#bug-dnl-007) · [TEST-DNL-641](../testing/README.md#test-dnl-641) through [TEST-DNL-647](../testing/README.md#test-dnl-647).

At `cf59390`, regressions exposed missing messages and error detail. Seven cases (26 assertions) passed after correction, including monthly failure and retry. Mocked reports covered invalid status, URL selection plus warning for multiple links, provider failure detail, and exhaustion after 50 polls. All three mutations were detected via URL warning, timeout error and provider reason checks. Three help topics and the full suite passed. Provider failure/retry was exercised with a temporary log.

**Provenance.** `verification/F07/` contains `show_historical_retrieval.R`, `run_mutations.R`, examples, logs, hash and documentation checks.

### VER-DNL-016

**Private configuration test setup**

[REQ-DNL-016](../requirements/README.md#req-dnl-016)

[BUG-DNL-016](../known_bugs_and_findings/README.md#bug-dnl-016) · [TEST-DNL-821](../testing/README.md#test-dnl-821), [TEST-DNL-822](../testing/README.md#test-dnl-822).

At `c0234492`, the same tracked-only scratch suite exited 1 with exactly two file-level `read.dcf()` errors before removing the unused reads, and exited 0 afterward with both recorded provider workflows. The replay required no synthetic DCF or extra runner attachment. The before/after result isolates setup sensitivity.

**Provenance.** `verification/F16/{RESOLUTION.md,baseline-suite.log,after-suite.log,FINAL_FILE_HASHES.csv}`.

### VER-DNL-023

**PurpleAir completion-log guard**

[BUG-DNL-023](../known_bugs_and_findings/README.md#bug-dnl-023) · [VER-DNL-003](#ver-dnl-003).

The first independent failure/retry run produced five runtime errors at `dplyr::nrow`. Substituting the base `nrow()` resolved the prerequisite and allowed the later incomplete-month behavior to be tested. The earliest namespace errors were recorded separately from the behavioral mutation results. A lazy message helper was forced before comparing the log in subsequent runs.

**Provenance.** `verification/F03/RESOLUTION.md`, `verification/F03/original-log-guard-error.log`, `verification/F03/regression-before-lazy-check.log`, and `verification/F03/regression-before.log`.

### VER-DNL-024

**Clarity export datasource validation**

[REQ-DNL-318](../requirements/README.md#req-dnl-318) · [REQ-DNL-405](../requirements/README.md#req-dnl-405)

[BUG-DNL-024](../known_bugs_and_findings/README.md#bug-dnl-024) · [TEST-DNL-352](../testing/README.md#test-dnl-352), [TEST-DNL-362](../testing/README.md#test-dnl-362), [TEST-DNL-363](../testing/README.md#test-dnl-363), [TEST-DNL-451](../testing/README.md#test-dnl-451), [TEST-DNL-442](../testing/README.md#test-dnl-442).

The offline probe reproduced a missing-ID reference filename. The NULL regression first failed with a `slice()` error, then passed with a clear error and empty output directory. Empty returns, missing columns, `NA`, and blank or later-row missing IDs were verified after correction. The replay used the real parser, preserved completion-log bytes and wrote no archives for invalid CSVs. A first-row-only mutation failed the subsequent-row and no-output checks. Early/late March PurpleAir calendar replay passed, as did the full offline suite and Clarity help checks.

**Provenance.** `verification/TEST_SUITE/RESULTS.md` under Clarity download validation, `verification/TEST_SUITE/download-reference-*.log`, `verification/TEST_SUITE/download-purpleair-calendar.log`, `verification/TEST_SUITE/download-final-full.log`, and the Clarity datasource mutation in `verification/MUTATION_REPORT.md`.

### VER-DNL-301

**Calendar, time and replay baseline**

[REQ-DNL-302](../requirements/README.md#req-dnl-302) · [REQ-DNL-305](../requirements/README.md#req-dnl-305) · [REQ-DNL-403](../requirements/README.md#req-dnl-403)

[BUG-DNL-101](../known_bugs_and_findings/README.md#bug-dnl-101), [BUG-DNL-102](../known_bugs_and_findings/README.md#bug-dnl-102), [BUG-DNL-104](../known_bugs_and_findings/README.md#bug-dnl-104) · [TEST-DNL-002](../testing/README.md#test-dnl-002), [TEST-DNL-321](../testing/README.md#test-dnl-321), [TEST-DNL-322](../testing/README.md#test-dnl-322), [TEST-DNL-006](../testing/README.md#test-dnl-006), [TEST-DNL-008](../testing/README.md#test-dnl-008), [TEST-DNL-441](../testing/README.md#test-dnl-441), [TEST-DNL-442](../testing/README.md#test-dnl-442).

The tracked-only baseline at `c18f0a6` exited 1 with five expected failures. The winter UTC timestamp was shifted five hours; late-March archive names lacked February's first day; both Clarity frequencies used one second before the exclusive month end. Corrected runs preserved repeated-hour UTC instants, produced both filename date formats for leap February, and used `2024-03-01T00:00:00Z` as the exclusive end. Both recorded replays and later ordinary full suite passed. The corrected Clarity POST/poll fixture metadata uses the updated bounds and preserves the recorded readings. Two regenerated time topics passed UTF-8 help checks.

**Provenance.** `verification/TEST_SUITE/download-{baseline,time-before,time-help,helpers-after,regressions-after,approved-fixes-full}.log`, `verification/TEST_SUITE/RESULTS.md`, and `verification/VERIFICATION_REPORT.md` under Download suite baseline.

### VER-DNL-302

**PurpleAir status and both provider helper contracts**

[REQ-DNL-307](../requirements/README.md#req-dnl-307)

[BUG-DNL-113](../known_bugs_and_findings/README.md#bug-dnl-113) · [TEST-DNL-351](../testing/README.md#test-dnl-351), [TEST-DNL-371](../testing/README.md#test-dnl-371), [TEST-DNL-372](../testing/README.md#test-dnl-372), [TEST-DNL-373](../testing/README.md#test-dnl-373).

The independent status test failed before HTTP when httr2 received multiple IDs. Numeric/character vectors and the prejoined control were checked by a probe. After comma serialization the Black-box response and White-box request checks passed. A dropped-ID mutation failed only the targeted wire-format assertion. Separate focused runs passed the actual Clarity single-datasource POST and PurpleAir history URL/parser. History observation associations were matched by UTC timestamps so reply order could vary.

**Provenance.** `verification/TEST_SUITE/download-status-*.log`, `verification/TEST_SUITE/download-history-helper-after.log`, `verification/TEST_SUITE/download-clarity-post.log`, and `verification/TEST_SUITE/RESULTS.md` under Status correction and further download helper coverage.

### VER-DNL-303

**Valid partial Clarity data and QA/QC preservation**

[REQ-DNL-405](../requirements/README.md#req-dnl-405)

[TEST-DNL-452](../testing/README.md#test-dnl-452) · [VER-DNL-024](#ver-dnl-024).

The actual downloader and archive reader preserved missing PM2.5 and negative NO₂, recorded the error file for the absent tracked monitor, logged completion once, and skipped a repeat. Focused and ordinary full suites passed. The archive-value assertion rejected an isolated clamp from `-2.5` to zero.

**Provenance.** `verification/TEST_SUITE/download-clarity-partial-{focused,full,mutation}.log` and the Clarity measurement preservation section of `verification/MUTATION_REPORT.md`.

### VER-DNL-304

**Installed download line coverage**

Used `covr::package_coverage(<isolated-source-copy>, type = "tests", quiet = TRUE)` and `covr::tally_coverage(..., by = "line")` with covr 3.6.4 on R 4.4.2. The six files covered 635 of 668 instrumented lines. By file, `Download_Clarity.R` 92/101, `Download_PurpleAir.R` 75/78, `Download_HelperClarity.R` 146/162, `Download_HelperPurpleAir.R` 95/98, `Helper_Time.R` 64/64, and `Helper_File.R` 163/165.

**Provenance.** `verification/TEST_SUITE/download-coverage.log` and `verification/VERIFICATION_REPORT.md` under Download source coverage.

### VER-DNL-305

**Unlisted Clarity datasources**

[REQ-DNL-200](../requirements/README.md#req-dnl-200)

[BUG-DNL-103](../known_bugs_and_findings/README.md#bug-dnl-103) · [TEST-DNL-951](../testing/README.md#test-dnl-951), [TEST-DNL-952](../testing/README.md#test-dnl-952), [TEST-DNL-647](../testing/README.md#test-dnl-647).

At `9e32317` new workbook and splitter cases exposed the no-match paths. The corrected replay warned once per frequency about the two unlisted IDs and kept eligible tracked device and reference files exact. A valid sensor batch with no tracked reference match still archived the sensor data, left the reference directory empty, and wrote one April completion. The focused and full runs verified those results and the failure/retry case; five pre-existing calendar/time assertions remained until [VER-DNL-301](#ver-dnl-301). Both updated help pages passed.

**Provenance.** `verification/CLARITY_TRACKING/{RESULTS.md,before.log,focused.log,full.log,final.log}`.

### VER-DNL-306

**Monthly download automation modes**

[REQ-DNL-103](../requirements/README.md#req-dnl-103)

[TEST-DNL-961](../testing/README.md#test-dnl-961) through [TEST-DNL-964](../testing/README.md#test-dnl-964) · [VER-DNL-003](#ver-dnl-003).

At `82ad770`, the existing download suite passed. The updated focused run included both provider entry points, records routing and workflow dates. It verified automatic accept/reject, explicit overrides, manual confirmation, invalid settings, and valid full writes in `AUTO_REJECT`. The broader run passed 34 offline test groups using the same monthly exclusions as the confirmation run. Both regenerated help pages and source build passed. A mutation that accepted under `AUTO_REJECT` failed both workflows' archive/log assertions and was restored with matching SHA-256.

**Provenance.** `verification/{MUTATION_REPORT,VERIFICATION_REPORT}.md` and `verification/TEST_SUITE/RESULTS.md` under Monthly download automation modes. The focused filter was `^(Download_|Clarity_HistoricalReport$|Records_Folder$|Workflow_Dates$)`.

### VER-DNL-307

**User-confirmed live downloads.** The user reported that ordinary Clarity and PurpleAir downloads worked in their setup. The download handoff records the confirmation at workflow level. Calendar boundaries and incomplete-download handling have separate offline replay evidence. [INFO-DNL-001](<../other information/README.md#info-dnl-001>) · [VER-DNL-301](#ver-dnl-301) · [VER-DNL-306](#ver-dnl-306)

### VER-DNL-308

**Archive frequency comes from the filename.** The integration regression used three daily CSVs and a folder rename from `Archives` to `Hourly-Archives`. On the original `3fae0c4` source, the rename caused seven failures. Both Instant Report hourly label lists and all five hourly data lists contained one file each. With the fix, both folder names produced the expected daily IDs, filenames, and PurpleAir PM2.5 value, and all hourly results were empty. The regression passed all 30 assertions. [BUG-DNL-114](../known_bugs_and_findings/README.md#bug-dnl-114) · [TEST-DNL-965](../testing/README.md#test-dnl-965)

The filename unit test passed two assertions covering the supported positions in current and legacy names, a custom PurpleAir suffix, unrelated frequency text, an ambiguous name, and empty input. Restoring the full-path filters in an isolated copy reproduced the seven integration failures. Giving the trailing token precedence over the current PurpleAir and legacy frequency fields failed the unit test. The four regenerated help topics had the same `tools::checkRd()` diagnostics as the baseline. [TEST-DNL-966](../testing/README.md#test-dnl-966)

The unfiltered [TEST-GEN-903](../testing/README.md#test-gen-903) run used a disposable tracked copy of `3fae0c4` with the fix and tests. Windows R 4.6.2, Pandoc 3.14, and TeX Live 2026 ran 225 cases and 1,712 assertions in 59 files. The run reported zero failures, errors, or skips, and the same 65 warnings as [VER-GEN-308](#ver-gen-308). Both Qualtrics PDF cases rendered. The tested source, test, and generated help files matched the workspace files by SHA-256.

## monthly_qualtrics

### VER-MQL-001

**Canonical workbook headings**

[REQ-MQL-001](../requirements/README.md#req-mql-001)

[BUG-MQL-001](../known_bugs_and_findings/README.md#bug-mql-001) · [TEST-MQL-521](../testing/README.md#test-mql-521), [TEST-MQL-522](../testing/README.md#test-mql-522), [TEST-MQL-523](../testing/README.md#test-mql-523).

At `5a68792`, three new tests failed at the original readers. All three passed with the five heading substitutions. Five isolated reversions to metadata, location, personnel, and shortcode headings failed the intended cases. Restored source, tests and both shared R files matched the worktree hashes and the scratch source built. Both full suites retained the same two unrelated private-file errors until [VER-DNL-016](#ver-dnl-016).

**Provenance.** `verification/F01/` contains comparison logs, `MUTATIONS.csv`, five mutation logs, `RESTORATION_HASHES.txt` and the runner.

### VER-MQL-002

**Preserve recorded unresolved issues**

[REQ-MQL-002](../requirements/README.md#req-mql-002)

[BUG-MQL-002](../known_bugs_and_findings/README.md#bug-mql-002) · [TEST-MQL-541](../testing/README.md#test-mql-541) through [TEST-MQL-545](../testing/README.md#test-mql-545).

At `923b0f7`, a synthetic issue returned NULL. Independent tests reproduced ten failing assertions and one positive control. After correction the example retained a row and all five cases (11 assertions) passed. Both mutations, an empty-category return and replacement instead of append, were detected and restored. The restored scratch source built. The ordinary broader suite retained the two private-file errors later resolved by [VER-DNL-016](#ver-dnl-016).

**Provenance.** `verification/F02/` contains the minimal example and output, commands, focused and full runs, two mutations and restoration hashes.

### VER-MQL-008

**Survey distribution host and weekly reminder lookup**

[REQ-MQL-008](../requirements/README.md#req-mql-008)

[BUG-MQL-008](../known_bugs_and_findings/README.md#bug-mql-008) · [TEST-MQL-661](../testing/README.md#test-mql-661) through [TEST-MQL-664](../testing/README.md#test-mql-664), [TEST-WQL-665](../testing/README.md#test-wql-665).

At `b93c703`, five new cases exposed lost host arguments and the weekly reminder's row lookup. After correction 11 assertions passed for actual captured default and alternate request destinations and selected weekly rows. Four host/lookup mutations were detected. Five help topics and the full suite passed. These captures used mocked HTTP, dummy credentials and synthetic contacts.

**Provenance.** `verification/F08/` contains `show_distribution_host.R`, original and corrected request captures, `run_mutations.R`, hashes, suite and help logs.

### VER-MQL-201

**One-analyst roster and export validation**

[REQ-MQL-204](../requirements/README.md#req-mql-204)

[BUG-MQL-201](../known_bugs_and_findings/README.md#bug-mql-201) · [TEST-MQL-256](../testing/README.md#test-mql-256), [TEST-MQL-257](../testing/README.md#test-mql-257).

The pre-change reader filter passed 14 assertions. The corrected focused offline run passed 103, including five new assertions for the two readers. Both one-to-two-reader-limit mutations were detected and the build passed. Send and report integrations were outside this run.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F01.md` and matching entries in `verification/TEST_SUITE/RESULTS.md` and `verification/MUTATION_REPORT.md`.

### VER-MQL-202

**Publication confirmation and pending import retry**

[REQ-MQL-202](../requirements/README.md#req-mql-202)

[BUG-MQL-202](../known_bugs_and_findings/README.md#bug-mql-202) · [TEST-MQL-261](../testing/README.md#test-mql-261).

At `f7ccb87` the baseline helper run passed 60 assertions. Corrected focused run passed 77, including 17 for activation failure, publication failure, unpublished/wrong-survey responses, pending retry, and final logging. Three mutations detected premature logging, ignored publication status, and repeated import. Build passed. The later creation integration case passed in the unfiltered run. [VER-GEN-305](#ver-gen-305)

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F02.md` and matching entries in `verification/TEST_SUITE/RESULTS.md` and `verification/MUTATION_REPORT.md`.

### VER-MQL-203

**Qualtrics question request host**

[REQ-MQL-210](../requirements/README.md#req-mql-210)

[BUG-MQL-203](../known_bugs_and_findings/README.md#bug-mql-203) · [TEST-MQL-266](../testing/README.md#test-mql-266) through [TEST-MQL-269](../testing/README.md#test-mql-269).

The baseline focused run passed 58 assertions and the corrected run passed 81, including six new host assertions and the publication regression. All four route mutations failed as intended and the source built. The template integration replay still accepts the original proxy host as well as USF. Unit checks establish the verified default and override behavior.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F03.md`, `verification/TEST_SUITE/RESULTS.md`, `verification/MUTATION_REPORT.md`, and `verification/EXTERNAL_INTERFACES.md` under Weekly API findings.

### VER-MQL-204

**Resolved issue log assertion**

[REQ-MQL-208](../requirements/README.md#req-mql-208)

[BUG-MQL-204](../known_bugs_and_findings/README.md#bug-mql-204) · [TEST-MQL-244](../testing/README.md#test-mql-244) · [VER-MQL-334](#ver-mql-334).

The revised assertion passed an isolated evaluation against the original captured rows, rows in reverse order, and the April-only control. It rejected a missing April issue, an incorrectly open March issue, and a duplicate April issue. The updated full case later passed with PDF rendering. [VER-GEN-305](#ver-gen-305)

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F04.md`, `verification/TEST_SUITE/RESULTS.md` under Revised tracker assertion, and `verification/TEST_SUITE/monthly-qualtrics-mq-b04.log`.

### VER-MQL-205

**Snapshot helper documented return**

[BUG-MQL-205](../known_bugs_and_findings/README.md#bug-mql-205) · [TEST-MQL-205](../testing/README.md#test-mql-205).

`tools::parse_Rd()` and `tools::checkRd()` verified the documented return. The offline synthetic workbook probe created `CAMNMonitorTracking_2026-05-01.xlsx` with a matching source hash and returned `list(value = TRUE, visible = FALSE)` under `withVisible()`.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F05.md`, `verification/TEST_SUITE/monthly-qualtrics-snapshot-return.log`, and `verification/TEST_SUITE/RESULTS.md`.

### VER-MQL-206

**Multipart QSF import request**

[REQ-MQL-202](../requirements/README.md#req-mql-202)

[BUG-MQL-206](../known_bugs_and_findings/README.md#bug-mql-206) · [VER-MQL-313](#ver-mql-313).

The shared import helper passed 43 assertions, source build and a captured production request probe for the multipart `Import Survey` call. Offline creation replay accepted the updated contract. Acceptance by Qualtrics of an API-exported QSF and its own subsequent activation/publication remains a user-deferred live check.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F06.md`, `verification/MONTHLY_QUALTRICS/check-mq-i03-create-contract.R`, and `verification/TEST_SUITE/monthly-qualtrics-qsf-import-{build,unit}.log`.

### VER-MQL-207

**Monthly template update prerequisite**

[REQ-MQL-209](../requirements/README.md#req-mql-209)

[BUG-MQL-207](../known_bugs_and_findings/README.md#bug-mql-207) · [TEST-MQL-286](../testing/README.md#test-mql-286).

The focused offline run passed 79 baseline and 89 corrected assertions. The ten new assertions checked missing, empty and stale selected logs and one or two valid May markers. Three mutants allowing stale dates, requiring exactly one update, or accepting the weekly action were detected. The build passed, as did the creation integration case in the later unfiltered run. [VER-GEN-305](#ver-gen-305)

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F07.md` and matching entries in `verification/TEST_SUITE/RESULTS.md` and `verification/MUTATION_REPORT.md`.

### VER-MQL-208

**Empty response export guard**

[REQ-MQL-404](../requirements/README.md#req-mql-404)

[BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208) · [TEST-MQL-291](../testing/README.md#test-mql-291).

The offline run passed 89 baseline and 97 corrected assertions. Zero returned rows preserved both CSV hashes and produced no retrieval actions. A one-row retry wrote both exports and logged both actions. Mutations bypassing the empty guard or rejecting the valid retry were detected. The build passed. Live client behavior and the upstream scheduler response check remain pending under [VER-MQL-304](#ver-mql-304).

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F08.md` and matching entries in `verification/TEST_SUITE/RESULTS.md` and `verification/MUTATION_REPORT.md`.

### VER-MQL-209

**Whole-list recipient compatibility**

[REQ-MQL-203](../requirements/README.md#req-mql-203)

[BUG-MQL-209](../known_bugs_and_findings/README.md#bug-mql-209) · [VER-MQL-314](#ver-mql-314).

The offline replay confirmed use of the mailing list ID across calls and the handling of mocked acceptance. The provider's Create Distribution prose/form examples differ on `contactId` and `directoryId`. The user deferred the live check of accepted whole-list fields.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F09.md` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics distribution replay.

### VER-MQL-210

**Monthly retrieval deadline and Multiple link**

[REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-MQL-404](../requirements/README.md#req-mql-404)

[BUG-MQL-210](../known_bugs_and_findings/README.md#bug-mql-210) · [VER-MQL-314](#ver-mql-314) · [VER-MQL-331](#ver-mql-331).

Monthly distribution replays verified the Multiple link and correct invitation period. The user confirmed that the link can stay open after scheduled retrieval ends. The deadline policy is a user decision and the replay concerns captured request construction.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F10.md`, `verification/TEST_SUITE/RESULTS.md`, and `verification/DECISION_LOG.md` under Monthly invitation and repeat submissions.

### VER-MQL-211

**Template naming examples and parser warnings**

[BUG-MQL-211](../known_bugs_and_findings/README.md#bug-mql-211) · [VER-MQL-318](#ver-mql-318).

The offline probe matched the documented shortlist rows to packaged rows and parsed both example export CSVs. The monitor example produced device `555901` and answer `Online`. Both follow-up columns described the March `HealthFail`; response values included `Yes` and `Reconnected at site`. The check reproduced the three recorded mixed-description warnings. The user retained parser behavior and documented the naming formats.

**Provenance.** `verification/MONTHLY_QUALTRICS/MQ-F11.md` and `verification/TEST_SUITE/RESULTS.md` under Monthly Qualtrics template naming examples.

### VER-MQL-301

**Original helper unit run, coverage and mutations**

[TEST-MQL-201](../testing/README.md#test-mql-201) through [TEST-MQL-208](../testing/README.md#test-mql-208).

On a Windows R 4.4.2 scratch source copy at `f5980bc`, 18 existing unit cases and then 34 combined cases across nine contexts passed, including 16 new cases. The source built successfully. Initial scratch-file setup failed on a UTF-8 BOM and the correctly encoded retry passed. Mixed helper/workflow files were copied into case-only scratch files. Installed line coverage was 347/709 across Helper Main (78/257), Logic and Flow (35/132), Secondary (144/205), Monthly Template Update (38/63) and Helper Email (52/52). The denominator includes unselected workflow and Qualtrics paths.

Three isolated mutations were detected and source hashes matched after restoration. [TEST-MQL-203](../testing/README.md#test-mql-203) caught forced replacement changing answer IDs/order, [TEST-MQL-204](../testing/README.md#test-mql-204) caught selecting an old response pointer, and [TEST-MQL-206](../testing/README.md#test-mql-206) caught a plain answer falsely becoming an unresolved issue.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-unit-*.log`, `verification/TEST_SUITE/monthly-qualtrics-mutation-*.log`, and `verification/TEST_SUITE/RESULTS.md` under Monthly Qualtrics Survey unit run.

### VER-MQL-304

**Monthly unit scan and subsequent integration evidence**

On 2026-12-13 at `f53b16c`, 45 unit cases with 175 assertions across 12 contexts passed, and the isolated source package built on Windows R 4.4.2. The scan confirmed mappings for all 18 numbered integration and acceptance cases. Independent probes aligned two monthly template-update help topics with `invisible(TRUE)`; both passed `checkRd()`. Existing locale and testthat build-version warnings remained. The selected host, workbook and template-path units were extracted unchanged from files that also contain workflow cases.

The original individual results are [VER-MQL-311](#ver-mql-311) through [VER-MQL-324](#ver-mql-324) and [VER-MQL-331](#ver-mql-331) through [VER-MQL-334](#ver-mql-334). The later unfiltered suite passed the updated creation and issue carry-forward cases. The template update fixture accepts both the default and proxy host. Explicit default-host verification and the four proposed integration mutations remain open. The mutations cover host propagation ([TEST-MQL-224](../testing/README.md#test-mql-224)), latest response ([TEST-MQL-226](../testing/README.md#test-mql-226)), unresolved preservation ([TEST-MQL-230](../testing/README.md#test-mql-230)), and premature send logging ([TEST-MQL-232](../testing/README.md#test-mql-232)). [VER-GEN-305](#ver-gen-305) · [TEST-MQL-221](../testing/README.md#test-mql-221) · [VER-MQL-206](#ver-mql-206) · [VER-MQL-209](#ver-mql-209) · [VER-MQL-208](#ver-mql-208)

**Provenance.** `verification/SESSION_HANDOFF.md`, `verification/TRACEABILITY.csv`, `verification/TEST_SUITE/RESULTS.md` under Monthly Qualtrics final scan, `verification/MUTATION_REPORT.md` under Monthly Qualtrics Survey mutations, and history at `f53b16c` with the traceability and suite inputs.

### VER-MQL-311

**Template update**

[REQ-MQL-201](../requirements/README.md#req-mql-201) · [REQ-MQL-210](../requirements/README.md#req-mql-210)

[TEST-MQL-221](../testing/README.md#test-mql-221) passed 20 assertions for the three question GET/PUT pairs, workbook/CSV handoffs, and completion logging with synthetic responses. See [VER-MQL-203](#ver-mql-203) for the stricter default-host evidence.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i01.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics question replay.

### VER-MQL-312

**Template update failure**

[REQ-MQL-201](../requirements/README.md#req-mql-201)

[TEST-MQL-222](../testing/README.md#test-mql-222) passed six assertions for a 503 on the second update. The case stopped before QID67, retained the copied snapshot, and preserved existing logs and imports.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i02.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics question replay.

### VER-MQL-313

**Creation sequence**

[REQ-MQL-202](../requirements/README.md#req-mql-202) · [REQ-MQL-209](../requirements/README.md#req-mql-209)

[TEST-MQL-223](../testing/README.md#test-mql-223) passed 15 assertions for QSF export/import, activation, publication and creation-log behavior on repeat. Current gates are independently covered by [VER-MQL-202](#ver-mql-202) and [VER-MQL-207](#ver-mql-207). Live QSF acceptance remains in [VER-MQL-206](#ver-mql-206).

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i03.log`, `verification/TEST_SUITE/monthly-qualtrics-mq-i03-contract-probe.log`, and `verification/EXTERNAL_INTERFACES.md` under Qualtrics create contract.

### VER-MQL-314

**Distribution acceptance**

[REQ-MQL-203](../requirements/README.md#req-mql-203) · [REQ-MQL-008](../requirements/README.md#req-mql-008)

[TEST-MQL-224](../testing/README.md#test-mql-224) passed 14 offline assertions for the May survey, selected analyst roster, Multiple link, one `SendSurvey` after accepted request, and duplicate suppression. Whole-list field compatibility remains under [VER-MQL-209](#ver-mql-209).

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i04.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics distribution replay.

### VER-MQL-315

**Distribution rejection**

[REQ-MQL-203](../requirements/README.md#req-mql-203)

[TEST-MQL-225](../testing/README.md#test-mql-225) passed six assertions after a mocked HTTP 500. The surfaced error preserved roster and log bytes, leaving the send eligible to retry.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i05.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics rejection replay.

### VER-MQL-316

**Latest response retrieval**

[REQ-MQL-404](../requirements/README.md#req-mql-404)

[TEST-MQL-226](../testing/README.md#test-mql-226) passed nine assertions. Three unsorted submissions were reduced to the latest by `RecipientEmail`. April survey selection came from the explicit root, both log pointers and question descriptions were written, and decoy files were preserved.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i06.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics response replay.

### VER-MQL-317

**Retrieval export failure**

[REQ-MQL-404](../requirements/README.md#req-mql-404)

[TEST-MQL-227](../testing/README.md#test-mql-227) passed six assertions. The export error reached the caller and both saved CSVs and the monthly log stayed byte-identical. See [VER-MQL-208](#ver-mql-208) for the separate empty-client-return case.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i07.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics export failure replay.

### VER-MQL-318

**Historical report data**

[REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

[TEST-MQL-228](../testing/README.md#test-mql-228) passed 11 assertions. The April response and workbook selected the correct analyst and attached the March issue's resolution and note. The stub produced the expected scratch report. The tracker and decoys were preserved; the monthly log gained only retrieval pointers. Three mixed-description warnings were reproduced under [VER-MQL-211](#ver-mql-211).

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i08.log` and `verification/TEST_SUITE/RESULTS.md`.

### VER-MQL-319

**Missing historical descriptions**

[REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

[TEST-MQL-229](../testing/README.md#test-mql-229) passed five assertions. The selected root lacked the named April CSV even though the default root contained it. An error reached the caller before any external, submission or render call. Both scratch roots preserved file inventories and hashes.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i09.log` and `verification/TEST_SUITE/RESULTS.md`.

### VER-MQL-320

**Current report issue carry-forward**

[REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-002](../requirements/README.md#req-mql-002)

[TEST-MQL-230](../testing/README.md#test-mql-230) passed eight assertions. The May report preserved the open April `TrackingFail` for `555901` and added a May `HealthFail` for `555902`. One stub report was written with zero external calls. The log hashes matched and the three parser warnings were reproduced.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i10.log` and `verification/TEST_SUITE/RESULTS.md`.

### VER-MQL-321

**Confirmed submission and repeat**

[REQ-GEN-020](../requirements/README.md#req-gen-020) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

[TEST-MQL-231](../testing/README.md#test-mql-231) passed 20 assertions. One intercepted SMTP2GO request had expected recipients and attachment. The April log gained one `SendReport` after acceptance. A repeat with the workbook removed preserved the output and log and caused zero additional submission/render calls.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i11.log` and `verification/EXTERNAL_INTERFACES.md` under SMTP2GO acceptance replay.

### VER-MQL-322

**SMTP HTTP 200 without confirmed submission**

[REQ-GEN-119](../requirements/README.md#req-gen-119) · [REQ-GEN-020](../requirements/README.md#req-gen-020)

[TEST-MQL-232](../testing/README.md#test-mql-232) passed ten assertions. The first response surfaced partial rejection, and retry reached submission but surfaced zero success as missing acceptance. Both attempts preserved log and tracker. Each render reproduced the recorded parser warnings.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i12.log` and `verification/EXTERNAL_INTERFACES.md` under SMTP2GO failure replay.

### VER-MQL-323

**Render failure prevents email**

[REQ-GEN-020](../requirements/README.md#req-gen-020) · [REQ-MQL-209](../requirements/README.md#req-mql-209)

[TEST-MQL-233](../testing/README.md#test-mql-233) passed six assertions. A render error surfaced before an output or submission was produced. Scratch inventory and monthly log were unchanged.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i13.log` and `verification/TEST_SUITE/RESULTS.md`.

### VER-MQL-324

**Installed April PDF**

[REQ-GEN-018](../requirements/README.md#req-gen-018) · [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

[TEST-MQL-234](../testing/README.md#test-mql-234) passed 13 assertions at worktree baseline `6f1e64d`. The installed bundled template generated a 152,007-byte PDF with MD5 `0bdae56c615a412c2a039df905643f6e`. PDF.js extracted the April 2026 subtitle, both device IDs and both site codes. Inputs, tracker, log, and installed template hashes matched, with zero external calls. A failed first render was reproduced at a Windows short path; spelling out the full path in `TMPDIR`, `TMP`, and `TEMP` let both renders finish. The run used R 4.4.2, rmarkdown 2.31, Pandoc 3.8.3, pdfTeX 1.40.26, Deno 2.4.5, and PDF.js 2.8.335. The toolchain setup and invocation in the original results specify the local PDF.js module and scratch read permission.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-i14.log`, `verification/TEST_SUITE/RESULTS.md` under Render the installed monthly template locally, and `verification/F18/{check_bundled_render.R,extract_pdf_text.mjs}`.

### VER-MQL-331

**Invitation cycle**

[REQ-MQL-205](../requirements/README.md#req-mql-205) · [REQ-MQL-203](../requirements/README.md#req-mql-203)

[BUG-MQL-212](../known_bugs_and_findings/README.md#bug-mql-212)

[TEST-MQL-241](../testing/README.md#test-mql-241) passed nine assertions. The May 4 invitation named `05-2026`, pointed to the May survey reviewing April readings and appended one May `SendSurvey`. The initial case exposed an unsupported assertion about `SaveData`, which was replaced by the documented log marker check.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-b01.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics invitation replay.

### VER-MQL-332

**Eligible PurpleAir checklist**

[REQ-MQL-206](../requirements/README.md#req-mql-206) · [REQ-MQL-209](../requirements/README.md#req-mql-209)

[TEST-MQL-242](../testing/README.md#test-mql-242) passed 16 assertions. Captured checklists listed public `1234` and `654321` once each; private `34567` was absent when present in the workbook. Both runs wrote matching May snapshots and one update marker after the calls.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-b02.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics checklist replay.

### VER-MQL-333

**Response and issue note association**

[REQ-MQL-207](../requirements/README.md#req-mql-207) · [REQ-MQL-204](../requirements/README.md#req-mql-204) · [REQ-MQL-404](../requirements/README.md#req-mql-404)

[TEST-MQL-243](../testing/README.md#test-mql-243) passed nine assertions. The real May response and description files yielded the March `Yes` and maintenance note and both April `No` answers with their own notes. The collector preserved files and tracker.

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-b03.log` and `verification/EXTERNAL_INTERFACES.md` under Qualtrics issue review replay.

### VER-MQL-334

**Resolved issues and next survey**

[REQ-MQL-208](../requirements/README.md#req-mql-208) · [REQ-MQL-209](../requirements/README.md#req-mql-209)

[TEST-MQL-244](../testing/README.md#test-mql-244) passed nine assertions and failed the original tracker expectation. It rendered a May PDF, and both June follow-up questions offered only the open April issue. The tracker retained the March resolved row. The user confirmed that retention is allowed. The revised assertion-only evaluation and the later full case both passed. [VER-MQL-204](#ver-mql-204) · [VER-GEN-305](#ver-gen-305)

**Provenance.** `verification/TEST_SUITE/monthly-qualtrics-mq-b04.log`, `verification/TEST_SUITE/RESULTS.md` under the acceptance and revised assertion entries, and `verification/SESSION_HANDOFF.md` under Monthly verification still pending.

### VER-MQL-335

**Monthly QA PDF cell fit, padding and rules.** Inspected the supplied `DataQAReport - 2026-12-01.pdf` as layout evidence. The attached PDF uses 612-point-wide Letter pages. Text on pages 6 and 7 extended to 590 points, beyond the template's approximately 569-point right margin. The page 6 raster showed ID, Code and other text being covered by neighboring cells. The repository record retains measurements and replays the defect using synthetic data.

Ran the template unit test in disposable copies of `643bf43` and the corrected source. The baseline failed nine assertions covering fixed layout, page width, padding, rule thickness and available width for identifiers. The corrected template passed 16 assertions across its 16 tables. The original 20-point padding was reproduced by one isolated mutation and detected by two assertions. A separate mutation removed the identifier width reservation and failed the identifier fit assertion. Both restorations matched SHA-256 `3fbcc43f1e2d0ffca26652f6629f60ee29340ab83da1e94f7183cbf4451f1e3b`.

| Synthetic PDF measurement | Baseline | Corrected |
| --- | ---: | ---: |
| Rightmost text position (points) | 592 | 569 |
| Clarity health ID inset from the left margin (points) | 21.5 | 4.5 |
| Space from the ID text to the next divider (points) | 0.5 | 17.5 |
| Space from the Code text to the next divider (points) | -17.5 | 12.5 |
| Pages for the same inputs | 4 | 3 |

The negative gap measures text that extended beyond the divider. The replay uses prebuilt synthetic report parameters and renders the full bundled template directly. Monthly workflow integration cases and live operations were outside the run. [TEST-MQL-990](../testing/README.md#test-mql-990)

The wider offline run passed 126 cases and 872 assertions across 27 files with 37 plot and timezone warnings and zero failures, errors or skips. It selected files outside the Qualtrics workflows and mixed workflow-date tests, including the pure monthly template regression. The package build succeeded. `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes` reported the same two warnings and four notes as [VER-INR-016](#ver-inr-016). The installed template reproduced the corrected PDF measurements outside the checkout.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_MonthlyQALayout$`. Render and check the PDF with `Rscript --vanilla agent_info/verification/BUG-MQL-213.R <source-directory-or-installed> <output.pdf>`. The run used Windows R 4.6.2, testthat 3.3.2, flextable 0.10.5, rmarkdown 2.32, Pandoc 3.14, TeX Live 2026 pdfTeX 1.40.29 and pdftools 3.9.1. [PDF replay script](BUG-MQL-213.R) · [BUG-MQL-213](../known_bugs_and_findings/README.md#bug-mql-213) · [TEST-MQL-991](../testing/README.md#test-mql-991) · [DOC-MQL-004](../documentation/README.md#doc-mql-004)

### VER-MQL-336

**User-confirmed live monthly Qualtrics workflow.** The user reported that ordinary monthly creation, distribution and retrieval worked in their setup. The live no-response export and the scheduler's response-availability check remain open. The monthly handoff tracks those items and the remaining focused replays. [INFO-MQL-001](<../other information/README.md#info-mql-001>) · [BUG-MQL-208](../known_bugs_and_findings/README.md#bug-mql-208) · [VER-MQL-304](#ver-mql-304)

### VER-MQL-337

**Monthly retrieval credential regression.** On `d649d16` plus the new unit case, [TEST-MQL-992](../testing/README.md#test-mql-992) stopped at the unexpected credential-setup guard before reaching the mocked fetch. With the correction, the monthly credential and empty-export cases passed all 14 assertions. The focused run passed 27 cases and 120 assertions across six files with zero failures, errors, warnings or skips. Windows R 4.6.2 and testthat 3.3.2 used the local dependencies from [VER-WQL-302](#ver-wql-302). The regenerated monthly help passed `tools::checkRd()`.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with the filter `^(Qualtrics_(Monthly|Weekly)_RetrieveSurvey|Qualtrics_Helper_(Main|Secondary|LogicAndFlow)|Helper_Email)$`. The updated fixtures for [TEST-MQL-226](../testing/README.md#test-mql-226), [TEST-MQL-227](../testing/README.md#test-mql-227), [TEST-MQL-228](../testing/README.md#test-mql-228), and [TEST-MQL-243](../testing/README.md#test-mql-243) passed R parsing at that revision and later ran in the full suite. [VER-GEN-305](#ver-gen-305)

## weekly_qualtrics

### VER-WQL-301

**Weekly suite handoff and existing shared checks**

The 2026-12-13 handoff called for reviewing weekly period, roster, link expiry, and creation and retry gates before applying monthly expectations. It carried forward the host, selected-root, and confirmed-send cases and proposed a zero-row re-fetch with seeded CSVs and a valid retry. The user approved caller-owned Qualtrics credentials. The later focused and unfiltered runs provide the execution evidence for the implemented cases. [VER-MQL-008](#ver-mql-008) · [VER-GEN-004](#ver-gen-004) · [VER-GEN-020](#ver-gen-020) · [VER-WQL-314](#ver-wql-314) · [VER-GEN-305](#ver-gen-305) · [REQ-WQL-409](../requirements/README.md#req-wql-409)

**Provenance.** `verification/SESSION_HANDOFF.md` under Start here and Weekly cases to carry forward, `verification/EXTERNAL_INTERFACES.md` under Qualtrics API findings for weekly testing, and `verification/TRACEABILITY.csv`.

### VER-WQL-302

**Weekly retrieval credential regression.** On `d649d16` plus the new unit case, [TEST-WQL-666](../testing/README.md#test-wql-666) produced six assertion failures for session settings during and after the default, explicit-success and explicit-error calls. With the correction it passed all 12 assertions. The combined unit run passed 25 cases and 106 assertions across five files with zero failures, errors, warnings or skips. Windows R 4.6.2 and testthat 3.3.2 used local dependencies and a JDK for `mailR`. The regenerated help passed `tools::checkRd()`.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) in a disposable source copy with the filter `^(Qualtrics_Weekly_RetrieveSurvey|Qualtrics_Helper_(Main|Secondary|LogicAndFlow)|Helper_Email)$`. The mock fetch and write operations leave live services and saved workflow files outside the run. The later [TEST-WQL-110](../testing/README.md#test-wql-110) integration replay is recorded in [VER-WQL-303](#ver-wql-303).

### VER-WQL-303

**Weekly retrieval through report inputs.** [TEST-WQL-110](../testing/README.md#test-wql-110) passed all 15 assertions at `523caf2` plus the new integration case, with zero failures, errors, warnings or skips. The replay used Windows R 4.6.2 and testthat 3.3.2. A mocked three-row export for the week of March 29, 2026 retained Alex's 11:00 UTC response and Blair's 10:00 UTC response, wrote both files and log pointers in the selected root, and associated the answers with the two monitors in the April workbook snapshot. A simulated export error preserved the session settings and both CSVs and the log. The decoy root's file list and hashes matched the originals. The report identified the missing question-description file before rendering. Both the CSV operations and `extract_colmap()` ran with their package implementations.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with the file filter `^Workflow_QualtricsWeeklyResponses$` at the revision containing only this case in that file. For an isolated replay after additional cases are added, stage this case alone in the disposable source copy. The client, render, email and external HTTP boundaries were mocked. The replay provides local evidence for saved report inputs. The distinct zero-row export case [TEST-WQL-111](../testing/README.md#test-wql-111) is recorded in [VER-WQL-304](#ver-wql-304).

### VER-WQL-304

**Zero-row weekly re-fetch.** [TEST-WQL-111](../testing/README.md#test-wql-111) ran at `1ee76de` plus the isolated new case on Windows R 4.6.2 and testthat 3.3.2. It passed two assertions for the selected survey and preserved session settings and failed five assertions. The call returned normally, all three saved file hashes changed, the response CSV contained zero rows, the question CSV contained `Empty export question text`, and the weekly log grew from four rows to six. That run stopped before the valid retry. The source consumed a synthetic parsed export, with the real `extract_colmap()` and file writers. [BUG-WQL-106](../known_bugs_and_findings/README.md#bug-wql-106)

The same isolated case passed all 14 assertions at `1ee76de` plus the approved guard. The empty fetch raised a clear error and all three hashes matched. A valid retry saved `R_retry` with `Online`, wrote the updated question text, and appended exactly two weekly retrieval entries. The caller's key and host matched at both fetches and after each call. The existing [TEST-WQL-666](../testing/README.md#test-wql-666) also passed nine assertions, for 23 combined with zero failures, errors, warnings or skips. The regenerated weekly retrieval help passed `tools::checkRd()`.

**Reproduce.** Stage just the `TEST-WQL-111` block in the disposable test file and run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Workflow_QualtricsWeeklyResponses$`. The case uses synthetic credentials and scratch files with the client and HTTP boundaries mocked.

### VER-WQL-305

**Weekly template upload-root selection.** The existing [TEST-WQL-590](../testing/README.md#test-wql-590) passed six assertions at `20161c6` with zero failures, errors, warnings or skips on Windows R 4.6.2 and testthat 3.3.2. The legacy argument and explicit upload root selected monitor `555902` and each appended `UpdateWeeklyTemplate` in root B. The default call selected monitor `555901` and appended one entry in root A. The case used real scratch workbooks and update logs and mocked the Qualtrics question read and modification.

**Reproduce.** Stage `TC-F04-010` and its fixture functions `write_workflow_tracking_workbook()` and `qualtrics_workflow_files()` from [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R) in `test-Workflow_WeeklyTemplateRootIsolated.R` in a disposable source copy. Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Workflow_WeeklyTemplateRootIsolated$`.

### VER-WQL-306

**Weekly reminder response file and host routing.** The existing [TEST-WQL-665](../testing/README.md#test-wql-665) passed all four assertions at `20161c6` on Windows R 4.6.2 with testthat 3.3.2 and zero failures, errors, warnings or skips. Both calls selected `response.csv` for March 1 from a mocked log with `other-week.csv` on March 8. The captured mailing-list, contact and distribution POSTs all used `https://usf.az1.qualtrics.com` on the default run and `https://ca1.qualtrics.com` on the explicit-host run. The case intercepted request execution and used a synthetic participant.

**Reproduce.** Stage `TC-F08-005` and the existing `f08_capture_requests()`, `f08_participants()`, `f08_list_paths`, `f08_distribution_path` and `f08_expect_send_hosts()` fixtures from [test-Qualtrics_DistributionHost.R](../../tests/testthat/test-Qualtrics_DistributionHost.R) in `test-Workflow_WeeklyReminderHostIsolated.R`. Run [TEST-GEN-903](../testing/README.md#test-gen-903) in the disposable copy with `^Workflow_WeeklyReminderHostIsolated$`.

### VER-WQL-307

**Weekly and monthly creation and send use the selected upload root.** The existing [TEST-MQL-589](../testing/README.md#test-mql-589) passed all 10 assertions at `20161c6` on Windows R 4.6.2 and testthat 3.3.2 with zero failures, errors, warnings or skips. The weekly workflow created `SV-created-1` once in root B, distributed it to `site-b@example.test`, and recorded `CreateSurvey` and `SendSurvey` in B. The same case verified the monthly counterpart and preserved `SV-default` in both default-root logs. Scratch workbooks, rosters and logs were real, with QSF, activation, successful publication, mailing-list and distribution calls mocked.

**Reproduce.** Stage `TC-F04-009` and its fixture functions `write_workflow_tracking_workbook()` and `qualtrics_workflow_files()` from [test-Qualtrics_WorkflowFiles.R](../../tests/testthat/test-Qualtrics_WorkflowFiles.R) in `test-Workflow_QualtricsCreateSendRootIsolated.R` in a disposable source copy. Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Workflow_QualtricsCreateSendRootIsolated$`.

### VER-WQL-308

**Weekly publication failure and send gate.** [TEST-WQL-667](../testing/README.md#test-wql-667) ran at `20161c6` plus the new case on Windows R 4.6.2 and testthat 3.3.2. It passed three assertions and failed four. The expected export, import, activation and publication calls occurred, publication surfaced the mocked HTTP 503, and the sender wrote no `SendSurvey` marker. The case found a completed `CreateSurvey` row during the publication request and after the error, and caught the sender attempting a mailing-list POST. The initial run stopped before the retry because the creation and send gates failed. The external HTTP boundary was mocked. [BUG-WQL-107](../known_bugs_and_findings/README.md#bug-wql-107)

The same case passed all 12 assertions with the correction. The 503 left creation pending, the sender made zero requests, and retry published the original imported ID and recorded one `CreateSurvey` row. An isolated unit probe also checked unpublished and mismatched-ID responses with mocked package helpers. Both preserved the pending ID and kept the completion log empty. Confirmed publication cleared the pending file, and a later call skipped the completed survey. The regenerated weekly creation help passed `tools::checkRd()`.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) in a disposable source copy with `^Workflow_QualtricsWeeklyCreation$`.

### VER-WQL-309

**Bundled weekly PDF and accepted email.** [TEST-WQL-668](../testing/README.md#test-wql-668) passed all 16 assertions at `e281825` plus the new case, with zero failures, errors, warnings or skips. Both calls rendered `CSV/Qualtrics/Weekly/Reports/WeeklyCommunitySensorReport - 2026-03-29.pdf` from the real saved CSV readers and April workbook. The first run preserved the log and made no send request. The second captured one SMTP2GO POST with the Maintainer and Admin addresses, the expected subject, and an attachment whose decoded bytes matched the PDF. The weekly log still matched its original hash when the request was submitted. The mock returned two accepted recipients, and the workflow appended one March 29 `SendReport` entry.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Workflow_QualtricsWeeklyReport$`. The run used Windows R 4.6.2, testthat 3.3.2, Pandoc 3.14 and local TeX Live 2026. Set `tinytex.install_packages = FALSE` and `tinytex.tlmgr.path` to the local `tlmgr`. The case renders the actual PDF twice and intercepts HTTP execution.

### VER-WQL-310

**Report send failures leave both send markers absent.** The existing [TEST-MQL-902](../testing/README.md#test-mql-902) passed all 13 assertions at `e281825` on Windows R 4.6.2 with testthat 3.3.2 and zero failures, errors, warnings or skips. The weekly and monthly report entry points raised the expected errors for an explicit rejection, a zero accepted count, and a reply missing the count. The weekly and monthly log actions remained `RetrieveResponse` after all six attempts. The case used real scratch logs and stubbed collectors, rendering, and SMTP2GO submission.

**Reproduce.** Stage `TC-F20-002` and its `f20_report_fixture()` helper from [test-Qualtrics_ReportSendLog.R](../../tests/testthat/test-Qualtrics_ReportSendLog.R) in `test-Workflow_ReportSendFailureIsolated.R`. Run [TEST-GEN-903](../testing/README.md#test-gen-903) in the disposable copy with `^Workflow_ReportSendFailureIsolated$`.

### VER-WQL-311

**Weekly invitation rejection and retry.** [TEST-WQL-669](../testing/README.md#test-wql-669) passed all 10 assertions at `e281825` plus the new case, with zero failures, errors, warnings or skips on Windows R 4.6.2 and testthat 3.3.2. Both captured distributions targeted `SV_week_published` and the two contacts read from the April workbook. HTTP 500 left the weekly log hash unchanged, the accepted retry appended exactly one `SendSurvey` for March 29, and the third call made no requests. The workbook and log were real scratch files. HTTP execution and the mailing-list settling wait were stubbed.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) in a disposable copy with `^Workflow_QualtricsWeeklyInvitations$`.

### VER-WQL-312

**Shared distribution link expiry.** On `e281825` plus the unit regression, the original helper failed all three new assertions. Both January 31 payloads contained a null expiry. February 28, 2026 at 19:30 New York time produced `2026-03-28T23:30:00Z` even though the UTC start date was March 1. With the UTC rollover correction, the captured expiries were `2026-02-28T12:00:00Z`, `2024-02-29T12:00:00Z` and `2026-04-01T00:30:00Z`, respectively. The ordinary-day replay also verified the subject month, the two-minute send delay and the June 18 expiry. The focused offline unit run passed 28 cases and 124 assertions across six files with zero failures, errors, warnings or skips. The regenerated distribution help passed `tools::checkRd()`. [TEST-MQL-015](../testing/README.md#test-mql-015) · [REQ-WQL-322](../requirements/README.md#req-wql-322)

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) in a disposable source copy with `^(Qualtrics_(Monthly|Weekly)_RetrieveSurvey|Qualtrics_Helper_(Main|Secondary|LogicAndFlow)|Helper_Email)$`. The run used Windows R 4.6.2 and testthat 3.3.2. HTTP execution was mocked.

### VER-WQL-313

**Invitation replay and package check after the expiry fix.** [TEST-WQL-669](../testing/README.md#test-wql-669) passed all 10 assertions at `c596298` on Windows R 4.6.2 with testthat 3.3.2 and zero failures, errors, warnings or skips. The expiry unit regression also detected two isolated mutations in that source revision. Calculating in local time failed the UTC month-boundary assertion, and rolling to the first day failed both January 31 assertions. Neither mutation caused a runtime error. SHA-256 checks confirmed restoration of the source in both copies.

`R CMD build --no-build-vignettes --no-manual` succeeded on `d649d16` and `c596298`. On Windows with `LC_ALL=C`, `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes` reported zero errors, two warnings and four notes on both builds. The check logs differed only in the scratch directory path. The warnings cover portable file names and missing documentation. The notes cover hidden files, package metadata, imports and visible bindings.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Workflow_QualtricsWeeklyInvitations$` for the invitation case or `^Qualtrics_Helper_Main$` for the expiry unit regression. Use the build and check options above with disposable source copies for the package comparison.

### VER-WQL-314

**Focused weekly verification closeout.** The reminder case [TEST-WQL-665](../testing/README.md#test-wql-665) passed all four assertions again at `c596298` on Windows R 4.6.2 and testthat 3.3.2 with zero failures, errors, warnings or skips. It used the isolated fixture and filter from [VER-WQL-306](#ver-wql-306). Both instances selected the saved response file for the target week. The mailing-list, contact and distribution requests all used the expected origin on each call.

The nine individually approved offline integration cases passed 100 assertions across their recorded runs. The cases cover template root selection, survey creation and publication retry, invitation rejection and retry, reminder routing, response retention, empty re-fetch, bundled PDF generation, and accepted and rejected report sends. The focused unit run passed 28 cases and 124 assertions. The package comparison used `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes`. The later unfiltered suite passed. Live weekly provider checks remain open. [VER-GEN-305](#ver-gen-305) · [VER-WQL-303](#ver-wql-303) · [VER-WQL-304](#ver-wql-304) · [VER-WQL-305](#ver-wql-305) · [VER-WQL-307](#ver-wql-307) · [VER-WQL-308](#ver-wql-308) · [VER-WQL-309](#ver-wql-309) · [VER-WQL-310](#ver-wql-310) · [VER-WQL-312](#ver-wql-312) · [VER-WQL-313](#ver-wql-313)

## analysis_report

### VER-ANL-012

**EPA 24-hour reference and NO₂ hourly labels**

[REQ-ANL-012](../requirements/README.md#req-anl-012)

[BUG-ANL-012](../known_bugs_and_findings/README.md#bug-anl-012) · [TEST-ANL-741](../testing/README.md#test-anl-741) through [TEST-ANL-745](../testing/README.md#test-anl-745).

At `1039005`, tests exposed stale labels and a missing reference caption. Five cases and 23 assertions then passed across the four plots and NO₂ table. PDF extraction from a 3.25-inch hourly plot verified the 35 µg/m³ annotation and reference-only caption. All five label, caption, placement, and table-argument mutations were detected. The annotation help and full suite passed.

**Provenance.** `verification/F12/` contains the before and after probes, mutation runs and restoration hashes, `pdf-check.txt`, regenerated help and suite runs.

### VER-ANL-013

**Table cutoff, plot display range, timezone and calibrated references**

[REQ-ANL-013](../requirements/README.md#req-anl-013) · [REQ-ANL-113](../requirements/README.md#req-anl-113) · [REQ-GEN-213](../requirements/README.md#req-gen-213) · [REQ-ANL-313](../requirements/README.md#req-anl-313)

[BUG-ANL-013](../known_bugs_and_findings/README.md#bug-anl-013) · [TEST-ANL-761](../testing/README.md#test-anl-761) through [TEST-ANL-771](../testing/README.md#test-anl-771), [TEST-INR-772](../testing/README.md#test-inr-772), [TEST-ANL-773](../testing/README.md#test-anl-773), [TEST-INR-774](../testing/README.md#test-inr-774), [TEST-GEN-775](../testing/README.md#test-gen-775), [TEST-INR-776](../testing/README.md#test-inr-776), [TEST-ANL-777](../testing/README.md#test-anl-777) through [TEST-ANL-780](../testing/README.md#test-anl-780).

| Scope | Recorded result |
| --- | --- |
| Table cutoff | Six focused cases at baseline `d737d26` with the correction, three detected mutations, and both synthetic PM2.5 and NO₂ PDFs rendered. The knitted sources included all 130 and 322 expected entries. Equality at 500 and the timestamped figure lists were checked. |
| Plot display | Nine focused cases at `147e8dc` with the correction. For 10, 20, 30 and 90 µg/m³, the displayed limits were 0–60, median 25, mean 37.5, with a timestamped list containing 90. Both PDFs rendered and the knits contained all 134 and 325 expected entries. Four mutations covered the statistics before clipping, equality at 60, figure details, and the 500 boundary. |
| Timezone | Seven cases covered fixed UTC−05, Eastern daylight time, date/hour grouping, local month request boundaries and both instant report entry points. Both analysis templates knitted with converted timestamps. Three isolated mutations and 11 help checks passed. |
| Calibrated references | Four targeted cases at `639761c` with the correction covered absent raw fields, named legend labels and an empty raw table. Both templates knitted with genuine series warnings and no raw reference values. Three isolated mutations were detected and restored. |

All four final suites passed with recorded warnings. The archived driver selects mutations with its mode flags, such as `--plot-range`. `check_report_output.R` takes the scratch source and local Pandoc directory. See [VER-ANL-021](#ver-anl-021) for the later installed outputs and comparison build checks.

**Provenance.** `verification/F13/` contains the four phases with commands, example `.txt` output, `check_report_output.R`, mutation driver/logs and before, after, knit, PDF and help results. `verification/MUTATION_REPORT.md` lists each change and detecting case.

### VER-ANL-021

**Monthly analysis output and installation**

[REQ-ANL-201](../requirements/README.md#req-anl-201) · [REQ-ANL-202](../requirements/README.md#req-anl-202)

[BUG-ANL-021](../known_bugs_and_findings/README.md#bug-anl-021) · [TEST-ANL-764](../testing/README.md#test-anl-764), [TEST-ANL-769](../testing/README.md#test-anl-769), [TEST-ANL-773](../testing/README.md#test-anl-773), [TEST-ANL-971](../testing/README.md#test-anl-971), [TEST-GEN-863](../testing/README.md#test-gen-863).

On 2026-12-14, baseline `feb93a3` passed its suite and the new checks reproduced the diagnostic in knitted PM2.5 and NO₂ boxplot sections. The final source suite passed 190 cases and 1,257 assertions with 62 warnings and zero skips. The focused run passed 50 cases and 318 assertions. Four isolated mutations were detected and restored. They covered the wrong legend aesthetic, removal of the selected-month output destination, provisioning after a declined setup prompt, and unsanitized Windows knitr figure paths.

The scratch package built and installed, and both bundled and custom analysis outputs landed in `Analysis-Report/2026-04/`; the custom HTML embedded its plot. The installed PDF run called `render_monthly_analysis_reports(as.Date("2026-04-16"), ...)` using real scratch sensor/reference CSVs and a monitor workbook. PDF.js confirmed charts, cutoff notes and absence of the reported diagnostic in both PDFs. Archive input hashes matched before and after. A separate fixture knitted the expected 134 and 325 cutoff entries. Five help topics passed `checkRd()`. The recorded comparison `R CMD check --no-manual --ignore-vignettes --no-tests --no-examples` found the same one warning and four notes at final and baseline `c564449`; final check no longer listed knitr as unused. Tools included R 4.4.2, ggplot2 4.0.3, rmarkdown 2.31, Pandoc 3.8.3, and local pdfTeX.

**Provenance.** `verification/VERIFICATION_REPORT.md`, `verification/TEST_DESIGN.md`, `verification/REQUIREMENTS.md`, and `verification/MUTATION_REPORT.md` sections Monthly analysis report output, `verification/F18/{check_bundled_render.R,extract_pdf_text.mjs}`, `verification/F13/check_report_output.R`, and corresponding traceability rows.

### VER-ANL-022

**Windows knitr figure paths**

[REQ-ANL-202](../requirements/README.md#req-anl-202)

[BUG-ANL-022](../known_bugs_and_findings/README.md#bug-anl-022) · [TEST-GEN-863](../testing/README.md#test-gen-863) · [VER-ANL-021](#ver-anl-021).

The isolated mutation leaving backslashes in the figure prefix was detected. The installed custom template embedded its plot with the corrected path. The installed monthly Qualtrics PDF's separate Windows short-path behavior is recorded under [VER-MQL-324](#ver-mql-324).

**Provenance.** `verification/MUTATION_REPORT.md` under Monthly analysis report output, `verification/VERIFICATION_REPORT.md`, and `verification/F18/check_bundled_render.R`.

### VER-ANL-023

**Monthly analysis reports under `CSV`**

On 2026-12-16, the updated destination and setup regressions failed nine assertions against `9ac1bb9`. With the fix, the eight focused test files passed 50 cases and 319 assertions with 38 warnings and no skips. The runner used R 4.6.2 and excluded the unused `mailR` import from the scratch copies because Java was unavailable. [BUG-ANL-023](../known_bugs_and_findings/README.md#bug-anl-023) · [REQ-ANL-201](../requirements/README.md#req-anl-201) · [TEST-GEN-864](../testing/README.md#test-gen-864) · [TEST-ANL-773](../testing/README.md#test-anl-773) · [TEST-ANL-971](../testing/README.md#test-anl-971) · [TEST-ANL-972](../testing/README.md#test-anl-972)

The production renderer and both bundled templates wrote PDFs to `CSV/Analysis-Report/2026-11/` using the synthetic data from the historical `verification/F13/check_report_output.R` fixture, shifted to November. Both returned paths and PDF headers matched. The successful render used Pandoc 3.14 and TinyTeX outside the sandbox after the sandboxed run hit an AppData path error. All four updated help topics passed `tools::checkRd()`.

### VER-ANL-024

**Offline Analysis Report helper results.** At `9eb6b5c`, the unit baseline passed 27 cases and 112 assertions across five files. With the new assembly cases and the strengthened cutoff fixture, the run passed 29 cases and 150 assertions across six files. Both runs recorded 29 ggplot2 warnings and zero failures, errors or skips. The warnings were 27 deprecations and two notices about missing plot data. The isolated ordering probe at baseline and after the documentation update returned `Z900, A100` for the metadata and both reading lists. The updated help passed `tools::checkRd()` after roxygen2 8.1.2 regenerated the topic. [BUG-ANL-024](../known_bugs_and_findings/README.md#bug-anl-024) · [TEST-ANL-013](../testing/README.md#test-anl-013) · [TEST-ANL-973](../testing/README.md#test-anl-973)

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with `^(Analysis_(AveragingLabels|HelperFunction|ReferenceSeries|TableCutoff)|Helper_Time|Report_Timezone)$` in a disposable source copy. Omit `TC-F13-004` and `TC-F13-019` and retain only `TC-F13-010` and `TC-F13-011` from the timezone file to reproduce the helper selection. The baseline also omits `Analysis_HelperFunction`. The runs used Windows R 4.6.2, testthat 3.3.2, dplyr 1.2.1, ggplot2 4.0.5, flextable 0.10.5, rmarkdown 2.32 and `LC_ALL=C`. `TEST-ANL-109` awaits review.

### VER-ANL-025

**PurpleAir hourly raw field name.** On the `9eb6b5c` loader, the unit case passed the daily assertion and failed the hourly assertion at the raw column name. With the rename, both assertions passed. The focused helper selection passed 30 cases and 152 assertions across seven files with 29 existing ggplot2 warnings and zero failures, errors or skips. The regenerated loader help passed `tools::checkRd()` using UTF-8 input. [REQ-ANL-409](../requirements/README.md#req-anl-409) · [BUG-ANL-025](../known_bugs_and_findings/README.md#bug-anl-025) · [TEST-ANL-974](../testing/README.md#test-anl-974)

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Analysis_CalculateMain$` for the unit regression. Add `CalculateMain` to the focused filter from [VER-ANL-024](#ver-anl-024) for the wider run under the same runtime and package versions. The test uses a scratch archive directory and stubbed file discovery, archive reads and metadata. The documentation check used `tools::parse_Rd(..., encoding = "UTF-8")`. The archive-to-PDF integration case has a separate review.

### VER-ANL-026

**Monthly archive-to-PDF integration.** On December 18, 2026, the replay at `82adcbe` used 16 synthetic archive CSVs across March and April and two tracking workbooks. The April renderer used the explicit workbook, preserved the expected device IDs, sites, timestamps and row counts, and exposed the corrected hourly PurpleAir raw field. The daily Clarity raw PM2.5 readings `0, 10, 20` yielded a median of `10`. The hourly raw NO₂ table counted two readings with a median of `27.5`, and the PDF listed `501 ppb` at `2026-04-04T12:00:00Z`. The reference appeared in calibrated results, and Pandoc confirmed the ALT-CF3 claim, `pm2.5_alt`, and both links in the opening calibrated statistics paragraph. [TEST-ANL-109](../testing/README.md#test-anl-109) · [Replay script](TEST-ANL-109.R)

Both PDFs landed under `CSV/Analysis-Report/2026-04/`. PM2.5 had six pages and NO₂ had five. Each paired-plot page showed the chart and cutoff notes, and text extraction confirmed the averaging labels. All 20 input hashes matched after rendering. The replay used real files and rendering with zero provider calls or mocks.

**Reproduce.** Run `Rscript --vanilla agent_info/verification/TEST-ANL-109.R <source-directory> <scratch-parent>` with a UTF-8 locale, local Pandoc and pdfLaTeX on `PATH`, and the package dependencies, `pkgload`, `pdftools`, and testthat installed. The final run used Windows R 4.6.2, Pandoc 3.14, pdfTeX 1.40.29 from the disposable TeX Live 2026 distribution, pdftools 3.9.1, and `LC_ALL=English_United States.UTF-8`. The first render exposed a mixed-separator path assertion, which was corrected by normalizing both paths. The `C` locale displayed a literal microgram placeholder in one chart axis. The UTF-8 replay showed the proper unit, and the replay now checks for that placeholder. Poppler reported local font lookup messages during raster previews. The reviewed pages displayed both charts and their units.

### VER-ANL-027

**Installed Analysis Report templates.** On December 18, 2026, `eee8771` built and installed in a disposable R library. A fresh R session outside the checkout resolved all six bundled templates inside that installation. With the default configuration, the April fixture produced a six-page PM2.5 PDF and a five-page NO₂ PDF. With a folder containing only a PM2.5 override, the renderer produced self-contained PM2.5 HTML with the override marker, `DTEST001` readings `0, 10, 20`, and an embedded plot. The bundled fallback produced a five-page NO₂ PDF. Both scenarios wrote under their own `CSV/Analysis-Report/2026-04/` directories. [TEST-ANL-865](../testing/README.md#test-anl-865) · [Replay script](TEST-ANL-865.R)

The render trace confirmed each bundled input was staged from its installed template and the custom input came from the configured folder. All six installed template hashes, the installed template inventory, and all 18 scratch input hashes matched after rendering. The three PDFs contained their expected statistics sections and charts. Pandoc emitted a MathJax command-line option deprecation warning during the HTML render.

**Reproduce.** Build with `R CMD build --no-build-vignettes --no-manual <source-directory>` and install the tarball with `R CMD INSTALL --library=<scratch-library> <tarball>`. Run `Rscript --vanilla agent_info/verification/TEST-ANL-865.R <scratch-library> <ANL-109-fixture> <scratch-parent>` using the fixture directory from [VER-ANL-026](#ver-anl-026), a UTF-8 locale, and local Pandoc and pdfLaTeX on `PATH`. The replay used Windows R 4.6.2, rmarkdown 2.32, Pandoc 3.14, pdfTeX 1.40.29, and pdftools 3.9.1.

### VER-ANL-028

**Focused Analysis Report regressions.** On December 18, 2026, `TEST-ANL-585` passed six assertions in isolation at `5c4d5e0`, with zero failures, errors, warnings or skips. Both real monthly archive loaders used workbook B. Clarity returned `D_B` and reference `R_B`, PurpleAir returned `555002`, and both monitor types were classified as co-located. The environment still pointed to workbook A after both calls. [TEST-ANL-585](../testing/README.md#test-anl-585) · [REQ-GEN-004](../requirements/README.md#req-gen-004)

At `f9b0e09`, `TEST-ANL-586` passed four assertions in isolation with zero failures, errors, warnings or skips. The analysis renderer forwarded workbook B to both loader stubs when specified, and environment workbook A when omitted. [TEST-ANL-586](../testing/README.md#test-anl-586)

At `f9b0e09`, `TEST-ANL-773` passed seven assertions in isolation with zero failures, errors, warnings or skips. With the same UTC instant, both loaders selected July for `America/New_York` and June for fixed UTC−05 (`Etc/GMT+5`). The two template calls per run received the matching timezone and the destination under `CSV/Analysis-Report/`. The invalid timezone raised before either loader ran. [TEST-ANL-773](../testing/README.md#test-anl-773)

At `f9b0e09`, `TEST-ANL-908` passed its assertion in isolation with zero failures, errors, warnings or skips. With the Auckland clock on December 19, 2026, omitting the date sent `2026-12-01` and `Pacific/Auckland` to both loader stubs. [TEST-ANL-908](../testing/README.md#test-anl-908)

**Reproduce.** In a disposable source copy, stage `TC-F04-005`, `f04_context()`, `f04_write_archives()`, and the existing lubridate attachment from `tests/testthat/test-Records_Folder.R` as `test-ANL_585.R`. For `test-ANL_586.R`, stage `TC-F04-006`, `f04_context()`, and the attachment. For `test-ANL_773.R`, stage `TC-F13-013` and `f13_source_template()` from `tests/testthat/test-Report_Timezone.R`. For `test-ANL_908.R`, stage only `TC-F20-008` from `tests/testthat/test-Workflow_Dates.R`. Run [TEST-GEN-903](../testing/README.md#test-gen-903) with the anchored filter for the reviewed case. The replays used Windows R 4.6.2, testthat 3.3.2, and lubridate 1.9.5. The records cases also used dplyr 1.2.1, openxlsx 4.2.9 and readxl 1.6.0. The date and timezone cases used tzdb 0.5.0 and rmarkdown 2.32. The stubbed cases used mockery 0.4.5.

### VER-ANL-029

**Final Analysis Report verification.** On December 18, 2026, the focused offline suite at `f9b0e09` passed **54 cases and 299 assertions** across 13 files. The installed, instrumented run matched every case outcome. Both recorded zero failures, errors or skips and 37 plotting warnings, comprising 35 ggplot2 deprecations and two missing-data notices. Both output-path and setup regressions passed without warnings. The archive-to-PDF and installed-template replays are recorded separately. [TEST-GEN-864](../testing/README.md#test-gen-864) · [TEST-ANL-971](../testing/README.md#test-anl-971) · [TEST-ANL-972](../testing/README.md#test-anl-972) · [VER-ANL-026](#ver-anl-026) · [VER-ANL-027](#ver-anl-027)

`R CMD build --no-build-vignettes --no-manual` succeeded for `9eb6b5c` and `f9b0e09`. With `LC_ALL=C`, `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes` reported zero errors, two warnings and four notes on both builds. Only the log directory differed in the check logs. The warnings cover portable file names and missing documentation. The notes cover hidden files, DESCRIPTION metadata, declared imports and visible bindings.

| Fault introduced in a disposable copy | Existing detector | Failed assertions |
| --- | --- | ---: |
| Pass the previous month to the Clarity loader in `render_monthly_analysis_reports()` | [TEST-ANL-773](../testing/README.md#test-anl-773) | 2 |
| Match daily and hourly readings by list position in `combine_and_sort()` while keeping the sorted device names | [TEST-ANL-973](../testing/README.md#test-anl-973) | 3 |

Both mutations failed at the intended assertions with zero runtime errors. SHA-256 checks confirmed restoration of both source files.

| Source file | Lines hit | Expressions hit | Branches hit |
| --- | ---: | ---: | ---: |
| `Analysis_CalculateMain.R` | 168/180 | 88/104 | 20/36 |
| `Analysis_HelperFunction.R` | 377/427 | 202/240 | 48/78 |
| `Report_HelperTemplate.R` | 29/30 | 27/28 | 13/16 |
| **Total** | **574/637 (90.1%)** | **317/372 (85.2%)** | **81/130 (62.3%)** |

The coverage counts describe the selected R source files. The template cases and the separate PDF and HTML replays exercise the R Markdown code.

**Reproduce the regression selection.** Use [TEST-GEN-903](../testing/README.md#test-gen-903), keep the complete `Analysis_AveragingLabels`, `Analysis_CalculateMain`, `Analysis_HelperFunction`, `Analysis_ReferenceSeries`, `Analysis_TableCutoff`, `Helper_File`, `Helper_Time`, and `Report_TemplatePaths` files, and stage these selections in a disposable source copy.

| File | Cases retained |
| --- | --- |
| `PurpleAir_IDRange` | `TC-F15-001`, `TC-F15-002` |
| `Records_Folder` | `TC-F04-001`, `TC-F04-002`, `TC-F04-005`, `TC-F04-006` |
| `Report_Timezone` | `TC-F13-010`, `TC-F13-011`, `TC-F13-013`, `TC-F13-015` |
| `Setup_Environment` | `TC-AR-001`, `TC-AR-002` |
| `Workflow_Dates` | Analysis assertions in `TC-F20-007` and all of `TC-F20-008` |

Use the same file filter with `testthat::test_check()` in the disposable coverage copy, set `options(covr.branch_coverage = TRUE)`, and run `covr::package_coverage(type = "tests")`. Summarize the three source files with `covr::tally_coverage()` for `line`, `expression`, and `branch`. The runs used Windows R 4.6.2, testthat 3.3.2, covr 4.1.0, dplyr 1.2.1, ggplot2 4.0.5, flextable 0.10.5 and rmarkdown 2.32.

## instant_report

### VER-INR-005

**Clarity Celsius screening and display**

[REQ-INR-005](../requirements/README.md#req-inr-005)

[BUG-INR-005](../known_bugs_and_findings/README.md#bug-inr-005) · [TEST-INR-601](../testing/README.md#test-inr-601) through [TEST-INR-604](../testing/README.md#test-inr-604).

Four cases and ten assertions passed after correcting the threshold and plot labeling. Independent synthetic values used the 140°F to 60°C conversion and exact cutoff behavior. All four isolated cutoff, equality, label and range mutations were detected. The source-template case and full suite passed without skips in the source copy.

**Windows incoming-check follow-up.** The CRAN Windows R-devel r91115 check failed in `TC-F05-004` because `params$myData` was atomic during plot setup. In a disposable copy of `59fa53b`, applying the template's extracted YAML defaults during `knitr::purl()` reproduced the error on Windows R 4.6.2 with knitr 1.52 and testthat 3.3.2. Setting the fixture after extraction passed all three plot assertions under the same probe. Fahrenheit-label and fixed-limit mutations still failed the case, and the template was restored after each run. The R-devel r91121 incoming file-URI check flagged `LICENSE.md` in the baseline tarball and found zero invalid file URIs in the corrected tarball.

Windows R-devel r91121 built version 1.0.0 with `R CMD build --no-manual`. `R CMD check --as-cran` on that tarball finished with `Status: OK`, including vignette rebuilds and both reference manual formats. The installed tests passed 1,761 assertions with 59 test warnings and two CRAN-mode skips. The local check enabled incoming file-URI validation and disabled remote incoming and system-clock checks.

**Provenance.** `verification/F05/` contains source-copy and baseline manifests, `run_mutations.R`, regression and docs logs, per-mutation results and restoration hashes.

### VER-INR-006

**Clarity internal humidity spike screening**

[REQ-INR-006](../requirements/README.md#req-inr-006)

[BUG-INR-006](../known_bugs_and_findings/README.md#bug-inr-006) · [TEST-INR-621](../testing/README.md#test-inr-621), [TEST-INR-622](../testing/README.md#test-inr-622), [TEST-INR-623](../testing/README.md#test-inr-623).

At `1415381`, original behavior failed two assertions. Corrected screening passed three cases and four assertions for the documented cutoff of 101%, override and strict comparison. The synthetic summary changed from four default outliers to two; none qualified with cutoff 102%. Both isolated mutations were detected and the full suite passed with existing warnings. The summary portion ran in isolation.

**Provenance.** `verification/F06/` includes `show_humidity_spikes.R`, before/after outputs, two isolated mutation logs and restored-source hashes.

### VER-INR-010

**Exactly 75 percent completeness**

[REQ-INR-010](../requirements/README.md#req-inr-010)

[BUG-INR-010](../known_bugs_and_findings/README.md#bug-inr-010) · [TEST-INR-701](../testing/README.md#test-inr-701) through [TEST-INR-704](../testing/README.md#test-inr-704).

At `3d694e4`, four new failures showed wrong boundary and mixed-issue colors. The corrected templates used yellow for missingness alone at 540 covered hours of 720 and red at 539 for both recent and archived tables for both providers. Four mutations were detected and the full suite passed. Synthetic checks inspected actual `flextable` background styles before PDF rendering.

**Provenance.** `verification/F10/` contains `show_completeness_colors.R`, before/after outputs, four mutation logs and restored-source verification.

### VER-INR-011

**Approved anomaly rules recorded in SOP v4**

[REQ-INR-011](../requirements/README.md#req-inr-011)

[BUG-INR-011](../known_bugs_and_findings/README.md#bug-inr-011).

The XML comparison confirmed changes limited to the revision header, two revision-record paragraphs and six rule paragraphs. Both documents loaded in `officer` and produced 134 summary rows each with the same metadata warning. The synthetic helper probe confirmed the approved 95% total-reading boundary, strictly more than 12 elapsed hours for prolonged readings, and greater than 100 µg/m³ spike cutoff. Both cube-unit superscripts remained in the SOP.

**Provenance.** `verification/F11/{DISCUSSION.md,RESOLUTION.md,show_anomaly_rules.R,example-run.txt,sop-v4-check.txt}`.

### VER-INR-014

**Distinct covered hours and prolonged-run gaps**

[REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-114](../requirements/README.md#req-inr-114)

[BUG-INR-014](../known_bugs_and_findings/README.md#bug-inr-014) · [TEST-INR-781](../testing/README.md#test-inr-781) through [TEST-INR-787](../testing/README.md#test-inr-787).

At `8f29371`, synthetic duplicates inflated coverage and missing bounds exposed errors. Corrected distinct-hour checks passed across both provider helpers and report workflows. The examples produced `Miss: 25.00 %` at the expected boundary and 99.87% missing for one valid March hour out of 744. The recorded April replay audit found zero ordinary-sensor duplicates. Four isolated mutations covered repeat counting, exclusive month end, off-hour rows, and missing values. Full suite and both help topics passed. Later gap checks verified an unobserved hour splits a flat run, duration is strict, and present rows with missing values can still form a run. The gap mutation was detected and restored, as recorded in [VER-GEN-020](#ver-gen-020).

**Provenance.** `verification/F14/`, including `audit_recorded_hours.R`, `recorded-hours-audit.txt`, `show_archive_completeness.R`, both example outputs, mutation driver, `gap-before.log`, documentation checks, and `verification/review-fixes-*.log`.

### VER-INR-015

**Clarity Device ID width and alarm-header clearance.** Tested December 16, 2026 in disposable copies of `c576cac` with the regression added, then with the template fix. The runner cleared service credentials and used synthetic status and archive values. Runtime was Windows R 4.6.2, testthat 3.3.2, flextable 0.10.5, rmarkdown 2.32, Pandoc 3.14, TeX Live 2026 pdfTeX 1.40.29 and pdftools 3.9.1. The R libraries and a portable JDK for `mailR` were provisioned in the scratch directory.

| Check | Baseline | Corrected |
| --- | --- | --- |
| Focused regression | Six failed assertions covering both status tables | Nine passed assertions |
| PDF gap from the end of `Communication` to the start of `Internal Sensors` | 7 points of overlap | 6 points of clearance |
| PDF distance between the left edges of the Device ID and Code cells in alarm history | 140 points | 76 points |
| Alarm history fallback text | Two lines, the first containing the hardware ID and `DeviceID` | Three lines containing `A6GWT63H,`, `DeviceID` and `not fetchable` |

The corrected current-status PDF table also showed the three lines, with 74 points between the two column starts. The replay checked that the entire label stays inside the Device ID column and compared template hashes before and after rendering. A trial with the two line breaks and default padding cleared the headers but broke `not fetchable` across lines. Reducing the Device ID right padding after sizing kept that phrase together. The installed package reproduced the same positions outside the checkout.

The isolated mutation replaced the display transformation with direct use of `StatusCheck`. It was detected by all six layout assertions across the two tables. The restored template matched SHA-256 `f95e76fcf0820af5ba5b52dada8206452254d0b360f6045640b8afd50e519700`. The matching and ordinary-ID paths are covered by the assertions. R package line coverage excludes the R Markdown chunks.

The adjacent report and helper test files passed before and after. The wider offline run passed **124 cases and 851 assertions across 25 files**, with 37 warnings in the analysis plot and report timezone tests and zero failures, errors or skips among the selected cases. The file selection excluded Qualtrics and mixed workflow-date files, including cases subject to [TEST-MQL-990](../testing/README.md#test-mql-990). The work used fixtures and mock boundaries throughout. `R CMD build --no-build-vignettes --no-manual` succeeded. `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes` completed with the same two warnings and four notes on baseline and corrected builds. The warnings cover filename portability and missing documentation, and the notes cover hidden files, package metadata, dependencies and visible bindings.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_ClarityStatusLayout$`. With the PDF toolchain and `pdftools` installed, run `Rscript --vanilla agent_info/verification/BUG-INR-015.R <source-directory> <output.pdf>`. Use `installed` in place of the directory to use a package from the active R library. [PDF replay script](BUG-INR-015.R) · [REQ-INR-318](../requirements/README.md#req-inr-318) · [TEST-INR-804](../testing/README.md#test-inr-804) · [BUG-INR-015](../known_bugs_and_findings/README.md#bug-inr-015)

### VER-INR-016

**Clarity Code column in archive completeness PDFs.** Tested December 16, 2026 in disposable copies of `0ccf81e` with synthetic `CompleteCheck` rows. The regression found two baseline failures. Code received 0.40 inches against its 0.73-inch content width, and the LaTeX table measured 7.369 inches against a printable width of 7.319 inches. The corrected table passed all five assertions for width, page fit, tracking codes, Time values and Time colors.

The section 3.1 PDF replay used the bundled LaTeX settings and measured the rasterized Time-cell edge against the PDF text coordinates. Positive gaps represent clearance. Negative gaps represent background fill covering the site code.

| PDF measurement in points | Baseline | Corrected |
| --- | ---: | ---: |
| Code to Time header gap | 6 | 29 |
| `MNM` to green Time fill | -1 | 26 |
| `JWP` to green Time fill | 3 | 30 |
| `THC` to yellow Time fill | 3 | 30 |
| `WMWM` to red Time fill | -15 | 12 |

An isolated mutation let Code scale with the measurement columns again. [TEST-INR-805](../testing/README.md#test-inr-805) caught the drop to 0.37 inches against the corrected style's 0.62-inch content width. Restoration matched SHA-256 `35982370de24316d0a7768e9ce68f7c6befb933708b6b9d5005f3a8a10052f2d`. The earlier Clarity status layout, completeness color and arithmetic, timezone and template-path regressions also passed. The timezone tests emitted eight existing ggplot2 deprecation warnings.

The wider offline suite passed **125 cases and 856 assertions across 26 files**, with zero failures, errors or skips and 37 warnings in analysis plot and report timezone tests. Qualtrics and mixed workflow-date files were outside this run, including cases subject to [TEST-MQL-990](../testing/README.md#test-mql-990). `R CMD build --no-build-vignettes --no-manual` succeeded. `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes` finished with the same two warnings and four notes as [VER-INR-015](#ver-inr-015). The installed package reproduced the corrected gaps outside the checkout. The installed full report also passed the earlier Device ID PDF replay.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_ClarityCompletenessLayout$`. Run `Rscript --vanilla agent_info/verification/BUG-INR-016.R <source-directory-or-installed> <output.pdf>` for the PDF replay. The replay uses `pdftools` for the text coordinates and pixel colors. It ran with Windows R 4.6.2, testthat 3.3.2, flextable 0.10.5, rmarkdown 2.32, Pandoc 3.14, TeX Live 2026 pdfTeX 1.40.29 and pdftools 3.9.1. [PDF replay script](BUG-INR-016.R) · [REQ-INR-319](../requirements/README.md#req-inr-319) · [BUG-INR-016](../known_bugs_and_findings/README.md#bug-inr-016) · [DOC-INR-003](../documentation/README.md#doc-inr-003)

### VER-INR-017

**SOP v6 output folder correction.** On December 17, 2026, a ZIP-part comparison verified that only the Word body and primary page header changed between v5 and v6. The paragraph comparison found the new revision-history entry and corrected folder in preparation step 3. The page header displays revision 6 and `12/17/26`. SOP v5 retained SHA-256 `062badea382cac6f99e85e404b83eb31bdffc26c1d992740192afdae86b3539c`. On Windows R 4.6.2, `officer::read_docx()` and `docx_summary()` parsed 128 body rows for v5 and 130 for v6. Both versions emitted the same three Word metadata and comments relationship warnings. [BUG-INR-017](../known_bugs_and_findings/README.md#bug-inr-017) · [REQ-INR-320](../requirements/README.md#req-inr-320) · [SOP v6](<../../human_doc/F1c_SOP-MonthlyAirSensorDataCheck - v6 Full Automation.docx>)

### VER-INR-018

**Offline Instant Report helper suite.** On December 17, 2026, the unit baseline at `9b233fd` passed 21 cases and 74 assertions. With the new cases, the unit suite passed 30 cases and 141 assertions, with zero failures, errors, test warnings, or skips. Both runs used Windows R 4.6.2, testthat 3.3.2, and dplyr 1.2.1. Four locale warnings occurred at R startup. The baseline selected archive completeness, prolonged runs, Clarity humidity, the three Clarity temperature helper cases, and date/time helpers. The updated run added the Clarity and PurpleAir report-helper files.

| Isolated mutation | Detecting cases | Failed assertions in the new case |
| --- | --- | ---: |
| Count duplicate archive hours in `check_archive_field_completeness()` | [TEST-INR-009](../testing/README.md#test-inr-009) and `TC-F14-001` | 3 |
| Let flat runs bridge a gap in `find_prolonged_hourly_runs()` | [TEST-INR-010](../testing/README.md#test-inr-010), `TC-F14-006`, and `TC-F14-007` | 9 |
| Exclude the threshold equality in the Clarity trend check | [TEST-INR-011](../testing/README.md#test-inr-011) | 4 |
| Exclude the threshold equality in the PurpleAir trend check | [TEST-INR-012](../testing/README.md#test-inr-012) | 4 |

SHA-256 restoration checks passed after each mutation. The mutated and restored files were in the disposable copy.

**Reproduce.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with `^(Archive_Completeness|Report_ProlongedSequences|Report_HelperClarity|Report_HelperPurpleAir|Clarity_Humidity|Clarity_Temperature|Helper_Time)$`. Stage `TC-F05-001` through `TC-F05-003` with their helpers in the disposable copy's Clarity temperature file so the filter selects only the approved unit cases.

### VER-INR-019

**PurpleAir Table 3 required headers.** The user approved the offline case and its rerun with the fix. In an isolated copy of `9b233fd` plus the regression, seven assertions passed and one failed. Sensor `123456`'s daily file lacked `sensor_index` and received `Normal` instead of `Missing`. After adding `time_stamp` and `sensor_index` to the shared required header list, the same regression passed all eight assertions, with zero errors, test warnings, or skips. Both incomplete files had `Exist` labels and `Missing` header results, and the complete sensor received `Normal` for both frequencies.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_GeneratePurpleAir$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1. Four locale warnings appeared at R startup. The real tracking workbook and archive CSVs were temporary, provider replies were synthetic, and the render stub captured Table 3 data without producing a PDF. [TEST-INR-806](../testing/README.md#test-inr-806) · [BUG-INR-018](../known_bugs_and_findings/README.md#bug-inr-018) · [REQ-INR-308](../requirements/README.md#req-inr-308)

### VER-INR-020

**Clarity Table 3 daily and hourly measurement headers.** The user approved the offline reproduction, the fix after confirmation, and regression testing. In an isolated copy of `03bfc1d` plus the test, nine assertions passed and eight failed. Every incomplete file received `Normal`, with one failure per omitted header and frequency. The two complete files also received `Normal`, and all ten files received `Exist` labels. Adding the four missing measurements to each frequency's header list changed all eight incomplete results to `Missing`. The unchanged integration test then passed all 17 assertions. The selected completeness, Clarity QA, and humidity units passed 11 cases and 53 assertions. The runs reported zero errors, test warnings, or skips.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_GenerateClarity$` for the integration test or `^(Archive_Completeness|Report_HelperClarity|Clarity_Humidity)$` for the unit cases. The Windows runs used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1. Four locale warnings appeared at R startup. The integration test used temporary local files and synthetic provider replies. The render stub captured Table 3 data in memory. [TEST-INR-807](../testing/README.md#test-inr-807) · [BUG-INR-019](../known_bugs_and_findings/README.md#bug-inr-019) · [REQ-INR-308](../requirements/README.md#req-inr-308)

### VER-INR-021

**Clarity archive coverage and section 3.1 colors.** In a disposable copy of `2de55d8` plus the approved Clarity case, the offline run passed 18 assertions with zero failures, errors, test warnings, or skips. The history requests used `2026-03-01T05:00:00Z` to the exclusive `2026-04-01T04:00:00Z` bound for `America/New_York`. The March UTC archive used 744 expected hours. `DTEST001` had 558 distinct measured hours and showed `Miss: 25.00 %` with yellow `#FFEE8C`. `DTEST002` had 557 and showed `Miss: 25.13 %` with red `#FAA0A0`. The Time results of `24.87 %` and `25.00 %` separately counted the hour with a recorded timestamp and an `NA` PM2.5 measurement. The percentages and cell colors matched the first run after the test reversed the rows and added another duplicate.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_ClarityArchiveCompleteness$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at R startup. The test reads the scratch workbook and archive CSVs through the package readers, mocks provider replies, and executes the bundled section 3.1 setup and table code with the workflow's captured parameters. The evidence covers the Clarity table in memory. [TEST-INR-107](../testing/README.md#test-inr-107) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-010](../requirements/README.md#req-inr-010)

### VER-INR-022

**PurpleAir archive coverage and section 3.1 colors.** In a disposable copy of `56fdb3b` plus the approved PurpleAir case, the offline run passed 18 assertions with zero failures, errors, test warnings, or skips. Each workflow call submitted one batched status request for `12345,123456` and one hourly history request per sensor, using `2026-03-01T05:00:00Z` to the exclusive `2026-04-01T04:00:00Z` bound for `America/New_York`. The archive retained 744 expected March UTC hours. Section 3.1 showed `Miss: 25.00 %` in yellow `#FFEE8C` for `12345` (558 hours of `pm2.5_atm`) and `Miss: 25.13 %` in red `#FAA0A0` for `123456` (557 hours). The Timestamp column separately counted the valid hour with an `NA` PM2.5 measurement. Both percentages and colors held after reversing archive rows and adding a duplicate.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_PurpleAirArchiveCompleteness$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at R startup. The real workbook and archive readers used scratch files. Synthetic status and history responses fed the workflow, and the test evaluated the bundled section 3.1 code in memory using the captured render parameters. [TEST-INR-107](../testing/README.md#test-inr-107) · [REQ-INR-014](../requirements/README.md#req-inr-014) · [REQ-INR-010](../requirements/README.md#req-inr-010)

### VER-INR-023

**Clarity report timezone and raw measurements.** In a disposable copy of `25bf1a7` plus the approved Clarity case, the offline test passed 26 assertions with zero failures, errors, test warnings, or skips. With an April 2 reference date, both requests started at `2026-03-01T05:00:00Z`. `America/New_York` ended at `2026-04-01T04:00:00Z` and the default fixed UTC−05 clock ended at `2026-04-01T05:00:00Z`, both exclusive. The same two March 8 UTC readings plotted at `01:00 −05:00` and `03:00 −04:00` in New York, and at `01:00 −05:00` and `02:00 −05:00` in the fixed zone.

The control sensor's 60 °C and 101% RH produced no outlier flags. The second sensor had one flag per field for 61 °C and 102% RH. Both original series reached the renderer, and the built temperature plot kept its two Celsius values. The user accepted the fixed humidity plot range. This test verifies humidity QA and the raw humidity values in the renderer input. [REQ-INR-005](../requirements/README.md#req-inr-005) · [REQ-INR-006](../requirements/README.md#req-inr-006)

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_ClarityTimezoneMeasurements$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at startup. The workflow read a temporary workbook and two archive CSVs, used synthetic status and history, and captured render inputs. The test evaluated the bundled Appendix A temperature plot code in memory. [TEST-INR-108](../testing/README.md#test-inr-108) · [REQ-GEN-213](../requirements/README.md#req-gen-213)

### VER-INR-024

**PurpleAir report clock, status table, and PM2.5 plot.** In a disposable copy of `fb5f94c` plus the approved PurpleAir case, the offline test passed 24 assertions with zero failures, errors, test warnings, or skips. With an April 2 reference date, both history requests for `123456` started at `2026-03-01T05:00:00Z`. The exclusive end was `2026-04-01T04:00:00Z` in `America/New_York` and `2026-04-01T05:00:00Z` with the default fixed UTC−05 clock. The status table displayed the same UTC last-seen instant as `2026-03-31T23:45:00-04:00` and `2026-03-31T22:45:00-05:00`, respectively. The March 8 plot showed `01:00 −05:00` and `03:00 −04:00` in New York, and `01:00 −05:00` and `02:00 −05:00` in the fixed zone. The built plot used `pm2.5_alt` values `10` and `18`. The renderer inputs also preserved the separate `pm2.5_atm` values `12` and `19`.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_PurpleAirTimezone$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at startup. The workflow read a temporary tracking workbook and archive CSV, used synthetic provider replies, and captured render inputs. The test evaluated the bundled status table and Appendix A PM2.5 plot code in memory. [TEST-INR-108](../testing/README.md#test-inr-108) · [REQ-GEN-213](../requirements/README.md#req-gen-213)

### VER-INR-025

**Clarity Appendix B archive sampling.** In a disposable copy of `d564bc9` plus the approved test and template comment corrections, the offline case passed 28 assertions with zero failures, errors, test warnings, or skips. Seeds `101` and `202` produced different five-row selections from the eight archived rows for `DTEST001`. Both tables included all three archived rows for `DTEST002`. Every row matched its archive device, converted timestamp, and eight measurement fields. The small archive's `2026-03-08T07:00:00Z` row displayed `2026-03-08T03:00:00-04:00`. A source diff verified the changes to the two templates consisted of their sampling comments.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_ClarityAppendixB$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at R startup. The workflow read a scratch workbook and two archive CSVs, used synthetic provider replies, and passed its captured parameters to the bundled Appendix B code in memory. [TEST-INR-808](../testing/README.md#test-inr-808) · [BUG-INR-020](../known_bugs_and_findings/README.md#bug-inr-020) · [REQ-GEN-220](../requirements/README.md#req-gen-220)

### VER-INR-026

**PurpleAir Appendix B archive sampling.** In a disposable copy of `3e9cc17` plus the approved test and timestamp comment correction, the offline case passed 22 assertions with zero failures, errors, test warnings, or skips. Seeds `101` and `202` produced different five-row selections from the eight archived rows for `12345`. Both tables included all three rows for `123456`, including its `2026-03-08T07:00:00Z` row displayed as `2026-03-08T03:00:00-04:00`. Every selected row matched its full source ID, `time_stamp` converted to the report timezone, raw and calibrated PM2.5, temperature, and humidity. A source diff verified the template edit consisted of the comment beside the `time_stamp` guard.

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_PurpleAirAppendixB$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at R startup. The real workbook and archive readers used temporary files, the provider stubs returned synthetic replies, and the bundled Appendix B code ran in memory with the captured render parameters. [TEST-INR-809](../testing/README.md#test-inr-809) · [BUG-INR-021](../known_bugs_and_findings/README.md#bug-inr-021) · [REQ-GEN-220](../requirements/README.md#req-gen-220)

### VER-INR-027

**Clarity default PDF acceptance.** On December 18, 2026, the approved case in a disposable copy of `0d08c6b` produced a readable two-page PDF at `CSV/Instant-Report/2026-04/Status of Clarity sensors - 2026-04-02.pdf` under the scratch upload root. The PDF contained `DTEST001`, `LAB1`, the QA and archived completeness sections, and both appendices. Appendix B displayed the UTC `2026-03-08T07:00:00Z` archive reading as `2026-03-08T03:00:00-04:00`. The text wrapped across three lines, so the check joined the fragments in the PDF Time column in reading order. The workbook, two archive CSVs, and bundled template matched their pre-render hashes. Only the Clarity status and history responses were mocked.

**Reproduce.** Run `Rscript --vanilla agent_info/verification/TEST-INR-810.R <source-directory> <scratch-parent>` with `pkgload`, `testthat`, and `pdftools` installed and Pandoc and pdfLaTeX available on `PATH`. The Windows run used R 4.6.2, Pandoc 3.14, TeX Live 2026 pdfTeX 1.40.29, and pdftools 3.9.1. The AppData TinyTeX path failed under the session's path restrictions. The passing run used a local copy of TinyTeX, and the verification script used `tlmgr` on `PATH` to direct the rendering driver to that distribution. R startup reported four locale warnings. [Acceptance script](TEST-INR-810.R) · [TEST-INR-810](../testing/README.md#test-inr-810) · [REQ-INR-320](../requirements/README.md#req-inr-320)

### VER-INR-028

**PurpleAir default PDF acceptance.** On December 18, 2026, the approved case in a disposable copy of `5989b01` produced a readable two-page PDF at `CSV/Instant-Report/2026-04/Status of Purple Air sensors - 2026-04-02.pdf` under the scratch upload root. The PDF contained `123456`, `LAB1`, the QA and archived completeness sections, and both appendices. The Appendix B Time column displayed `2026-03-08T03:00:00-04:00` for the March 8 `07:00Z` archive hour. The workbook, both CSVs, and bundled template matched their pre-render hashes. The status and history stubs received one request each for the expected sensor and history bounds.

**Reproduce.** Run `Rscript --vanilla agent_info/verification/TEST-INR-811.R <source-directory> <scratch-parent>` with `pkgload`, `testthat`, and `pdftools` installed and Pandoc and pdfLaTeX on `PATH`. The Windows run used R 4.6.2, Pandoc 3.14, TeX Live 2026 pdfTeX 1.40.29, and pdftools 3.9.1. It reused the local TinyTeX copy from [VER-INR-027](#ver-inr-027). R startup reported four locale warnings. [Acceptance script](TEST-INR-811.R) · [TEST-INR-811](../testing/README.md#test-inr-811) · [REQ-INR-320](../requirements/README.md#req-inr-320)

### VER-INR-029

**Clarity and PurpleAir early exit on invalid dates and missing archives.** In a disposable copy of `22d973c` plus the approved case, the offline run passed 21 assertions with zero failures, errors, test warnings, or skips. The production readers loaded both April CSVs. Each generator rejected `not-a-date`, April 2, 2099, and April 2, 2026 when the March archive was absent. Provider and renderer call counts stayed at zero across all six attempts. After each attempt, the temporary file and directory list and all input hashes matched the baseline. [TEST-INR-812](../testing/README.md#test-inr-812) · [REQ-GEN-120](../requirements/README.md#req-gen-120)

**Reproduce.** Run [TEST-GEN-903](../testing/README.md#test-gen-903) with `^Report_InstantDateGuards$`. The Windows run used R 4.6.2, testthat 3.3.2, and dplyr 1.2.1, with four locale warnings at R startup. Provider and renderer stubs counted calls and raised local errors if reached. [Test code](../../tests/testthat/test-Report_InstantDateGuards.R)

### VER-INR-030

**Final Instant Report verification.** On December 18, 2026, the final offline run at `c868394` passed **83 cases and 537 assertions** across 26 files. It recorded zero failures, errors, or skips and eight ggplot2 deprecation warnings in the existing report timezone regressions. Running the same file selection against the installed, instrumented package also passed 537 assertions. The environment used Windows R 4.6.2, testthat 3.3.2, dplyr 1.2.1, and ggplot2 4.0.5. The default-path PDF acceptance results for both providers are recorded in [VER-INR-027](#ver-inr-027) and [VER-INR-028](#ver-inr-028).

Both Clarity PDF layout replays passed with Pandoc 3.14, TeX Live 2026 pdfTeX 1.40.29, flextable 0.10.5, and pdftools 3.9.1. The alarm table had 6 points of header clearance. The Device ID to Code separation measured 76 points in alarm history and 74 points in current status. The archive completeness table had 29 points between the Code and Time headings and 12–30 points between the tracking codes and their neighboring Time fills. The retry used separate console and TeX log files and the disposable TinyTeX distribution from [VER-INR-027](#ver-inr-027). [TEST-INR-804](../testing/README.md#test-inr-804) · [TEST-INR-805](../testing/README.md#test-inr-805)

`R CMD build --no-build-vignettes --no-manual` succeeded for `9b233fd` and `c868394`. After scoping the Windows check processes to `LC_ALL=C`, both `R CMD check --no-tests --no-examples --no-manual --ignore-vignettes` runs completed with zero errors, two warning categories, and four note categories. The warnings cover filename portability and missing documentation. The notes cover hidden files, the license stub, declared imports, and visible bindings. The portability warning at `c868394` also lists SOP v6. Repository index lookups were unavailable in the session, and the installed dependencies passed the dependency check. Both bundled Instant Report templates in the installed package matched their source hashes.

| Isolated mutation | Detecting case | Failed assertions |
| --- | --- | ---: |
| Use the selected report timezone for the Clarity archive hour denominator | [TEST-INR-107](../testing/README.md#test-inr-107), Clarity | 6 |
| Make the PurpleAir yellow cutoff exclude exactly 75% coverage | [TEST-INR-107](../testing/README.md#test-inr-107), PurpleAir | 2 |
| Always select the first five Clarity Appendix B archive rows | [TEST-INR-808](../testing/README.md#test-inr-808) | 1 |

All three mutations failed at the expected assertions with zero runtime errors. Original-file SHA-256 checks passed after each restoration. The four earlier helper mutations are recorded in [VER-INR-018](#ver-inr-018).

`covr` 4.1.0 measured the following coverage in the installed package using the same 26 test files and branch instrumentation. The totals cover the six Instant Report source files listed below. The table and plot code in the R Markdown templates was exercised by the report cases and PDF replays.

| Source file | Lines hit | Expressions hit | Branches hit |
| --- | ---: | ---: | ---: |
| `Report_GenerateClarity.R` | 172/187 | 83/98 | 30/46 |
| `Report_GeneratePurpleAir.R` | 147/161 | 79/93 | 27/42 |
| `Report_HelperClarity.R` | 71/75 | 38/42 | 10/14 |
| `Report_HelperPurpleAir.R` | 84/84 | 49/49 | 15/16 |
| `Report_HelperCompleteness.R` | 34/34 | 30/30 | 12/12 |
| `Report_HelperTemplate.R` | 29/30 | 27/28 | 13/16 |
| **Total** | **537/571 (94.0%)** | **306/340 (90.0%)** | **107/146 (73.3%)** |

The unexercised generator branches include setup and credential errors, explicit output paths, the Clarity hardware ID fallback, and some report-level anomaly summaries. The installed branch run passed 537 assertions with the same eight deprecation warnings.

**Reproduce the regression selection.** Use [TEST-GEN-903](../testing/README.md#test-gen-903) with the anchored file names below. Use the existing PDF scripts in [VER-INR-015](#ver-inr-015) and [VER-INR-016](#ver-inr-016) for the layout replays.

```powershell
$agentInstantTests = @(
  'Archive_Completeness', 'Clarity_Humidity', 'Clarity_Temperature',
  'Download_HelperClarity', 'Download_HelperPurpleAir', 'Helper_File', 'Helper_Time',
  'PurpleAir_IDRange', 'Records_Folder', 'Report_ClarityAppendixB',
  'Report_ClarityArchiveCompleteness', 'Report_ClarityCompletenessLayout',
  'Report_ClarityStatusLayout', 'Report_ClarityTimezoneMeasurements', 'Report_CompletenessColors',
  'Report_GenerateClarity', 'Report_GeneratePurpleAir', 'Report_HelperClarity', 'Report_HelperPurpleAir',
  'Report_InstantDateGuards', 'Report_ProlongedSequences', 'Report_PurpleAirAppendixB',
  'Report_PurpleAirArchiveCompleteness', 'Report_PurpleAirTimezone', 'Report_TemplatePaths', 'Report_Timezone'
)
$agentTestFilter = '^(' + ($agentInstantTests -join '|') + ')$'
```

For coverage, stage those test files with `tests/testthat.R`, the test helpers, and fixtures in a disposable package copy. Set `options(covr.branch_coverage = TRUE)` before running `covr::package_coverage(type = "tests")`. Summarize the named `R/Report_*.R` files with `covr::tally_coverage()` for `line`, `expression`, and `branch`.

## miscellaneous

Shared run and environment evidence is recorded in [VER-GEN-301](#ver-gen-301).
