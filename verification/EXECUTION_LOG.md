# Investigation execution evidence

Date: 2026-12-10, America/New_York. Initial scope: protocol step 1. During that phase all writes were investigation artifacts under `verification/`; source, tests, fixtures, credentials and production state were not modified. The subsequent user-approved F-01 correction and executions are recorded in the follow-up section below.

## Repository/document inspection

Commands executed included the following (PowerShell, workspace root `D:\R\RCommunityAirSensor`):

```powershell
rg --files --hidden -g '!.git/**' -g '!.Rproj.user/**'
Get-Content -LiteralPath AGENT.md
Get-Content -LiteralPath TESTING_PROTOCOL.md
Get-Content -LiteralPath DESCRIPTION
Get-Content -LiteralPath NAMESPACE
git -c safe.directory=D:/R/RCommunityAirSensor status --short
git -c safe.directory=D:/R/RCommunityAirSensor rev-parse HEAD
git -c safe.directory=D:/R/RCommunityAirSensor log --all --date=short --format='%h %ad %s' -70
git -c safe.directory=D:/R/RCommunityAirSensor log -8 --format='%h %s' --stat
git -c safe.directory=D:/R/RCommunityAirSensor diff main...dev --stat
git -c safe.directory=D:/R/RCommunityAirSensor show 4344fca -- R/Download_PurpleAir.R R/Download_HelperPurpleAir.R
git -c safe.directory=D:/R/RCommunityAirSensor show 5a68792 -- R/Qualtrics_Helper_Main.R
git -c safe.directory=D:/R/RCommunityAirSensor rev-list --all --count
git -c safe.directory=D:/R/RCommunityAirSensor diff --quiet
```

Additional targeted `rg -n` and `Get-Content` commands inspected source call chains, tests, API endpoints, dependency calls, templates, schemas and configuration-variable names. Query results are documented in the source/docs/tests appendices rather than copied wholesale. DOCX/XML, PDF and workbook/fixture extraction methods are recorded in DOCUMENTATION_EVIDENCE.md and TESTS_CONFIGURATION_DATA.md. The SOP unit paragraphs were also checked directly as XML; paragraphs 40/88 contain plain `100 g/m` and a superscript `3` text run.

Results: source/test/configuration inventory completed; 34 commits reachable across local refs; initial tracked-file diff empty. No Git remote fetch, global safe-directory modification or production script sourcing occurred.

## Runtime metadata (not functional testing)

Rscript is installed but not on PATH. The explicit executable was used with `--vanilla`, which avoids project/user R startup files. Repository source was parsed, never sourced or evaluated.

```powershell
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla -e 'dput(R.version); print(.libPaths()); print(Sys.timezone()); print(Sys.getlocale()); print(utils::installed.packages()[,1:3])' 2>&1 | Out-File -LiteralPath verification/ENVIRONMENT.txt -Encoding utf8

& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla -e 'invisible(lapply(list.files(commandArgs(TRUE)[1],full.names=TRUE),parse,keep.source=TRUE)); print(length(list.files(commandArgs(TRUE)[1])))' R 2> verification/R_STARTUP_WARNINGS.txt | Out-File -LiteralPath verification/SOURCE_PARSE.txt -Encoding utf8
$rExitCode = $LASTEXITCODE
Add-Content -LiteralPath verification/SOURCE_PARSE.txt -Value "Rscript exit code: $rExitCode"

& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla -e 'write.csv(as.data.frame(utils::installed.packages()[,1:3]),file=commandArgs(TRUE)[1],row.names=FALSE)' verification/INSTALLED_PACKAGES.csv 2> verification/ENVIRONMENT_WARNINGS.txt
$rExitCode = $LASTEXITCODE

& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla -e 'print(exists(commandArgs(TRUE)[1],envir=baseenv(),inherits=FALSE)); print(get(commandArgs(TRUE)[1],envir=baseenv())); print(get(commandArgs(TRUE)[2],envir=baseenv()))' '%||%' months 2> verification/SYMBOL_WARNINGS.txt | Out-File -LiteralPath verification/BASE_SYMBOLS.txt -Encoding utf8
$rExitCode = $LASTEXITCODE
```

Results:

- R 4.4.2, `x86_64-w64-mingw32`, Windows UCRT; PowerShell 5.1.26100.10248. R reports timezone America/New_York, locale `C`.
- Source parse: 31 files, Rscript exit code 0. This establishes only that the files parse in this R version, not that any function behaves correctly.
- Installed-package CSV and base-symbol inspection: Rscript exit code 0. `%||%` exists in base; `months` is a base generic. No production function was called to produce these observations.
- DESCRIPTION Imports/Suggests were parsed as metadata in PowerShell and joined to INSTALLED_PACKAGES.csv to generate DEPENDENCIES.csv: 42 entries, 41 unique names, zero missing locally; `tibble` is declared twice. Key versions: httr2 1.1.2, lubridate 1.9.4, qualtRics 3.2.0, rmarkdown 2.31, httptest2 1.2.2, testthat 3.2.3. No packages were installed or upgraded.
- R emitted startup warnings setting LC_COLLATE, LC_CTYPE, LC_MONETARY and LC_TIME to C.UTF-8. Warnings are preserved; their effect on package behavior was not tested.

The first inline metadata command failed because nested quotes were stripped by Windows native argument passing (`unexpected symbol`). It did not evaluate package source. It was replaced by the quote-free metadata expression above. The first parse pipeline printed 31 but PowerShell reported pipeline failure while formatting stderr startup warnings; the command was repeated with stderr captured separately and explicit `$LASTEXITCODE`, establishing R exit 0. No source/configuration change was used to suppress these problems.

## External references and limits

Public-document searches/opens were executed through the web tool; successful sources, current versions, access date and failed-page limitations are in EXTERNAL_INTERFACES.md. This is documentation evidence, not live-service compatibility verification.

Not executed: `testthat`, `devtools::test`, `devtools::check`, `R CMD check`, report rendering, coverage, mutation testing, live API data queries, survey/email operations, setup routines, or destructive helper scripts. The baseline test-suite result is deliberately **not measured** in this step; section 11 execution belongs to later authorized work. Absence of a run must not be reported as passed or skipped tests.

## Final artifact checks

`git -c safe.directory=D:/R/RCommunityAirSensor diff --exit-code` and `git -c safe.directory=D:/R/RCommunityAirSensor diff --cached --exit-code` returned 0. Final status showed the original untracked inputs plus `verification/`; no tracked production/test/configuration changes were present. A read-only PowerShell check confirmed all relative Markdown links resolve and all six required protocol deliverable files exist. `Import-Csv verification/TRACEABILITY.csv` yielded zero data rows, as intended for its explicitly unpopulated step-1 schema. Independent read-only documentation and test/configuration consistency reviews found no material unsupported verification claims; minor line-reference and authority-wording corrections were applied.

## F-01 decision-led correction and execution

The user subsequently chose canonical workbook headings. See [F01/RESOLUTION.md](F01/RESOLUTION.md) for the exact change, test design, isolation/copy procedure, commands and results. The new test runner is [F01/run_tests.R](F01/run_tests.R); raw logs and five individual mutation records are in the same directory.

Execution order: existing suite baseline (two F-16 errors); new independent canonical tests against original source (three expected reader errors); five approved reference corrections; isolated canonical tests (three pass); full suite after change (same two F-16 errors); five independent isolated mutations (all detected); fixed-copy restoration/hash comparison; isolated package build (exit 0). No original test expectation was edited. Neither private configuration nor an installed package was used to manufacture passing output.

The first build command could not start because sandbox access to the temporary parent working directory was denied. It was rerun with required approval, then completed successfully. This is recorded as a pre-launch environment failure, distinct from R/test/package behavior. The build tarball remains in the temporary parent; it is not a workspace/release artifact.

Final F-01 checks: `git diff --check` passed. The tracked diff is exactly four source lines, five heading substitutions, in two R files. A new test file contains three regression cases. SHA-256 comparisons confirmed the restored isolated versions of both R files and the new test exactly match workspace versions. Requirements, traceability, test design, findings, mutation evidence, decision status and the verification report were updated. Coverage percentages, full R CMD check, live survey/report operations and scientific requirements outside F-01 were not verified.

## F-02 requested minimal example

Before a decision on F-02, the user requested a minimal example. Executed `Rscript --vanilla verification/F02/minimal_example.R` with the explicit R 4.4.2 executable. The script loads only the actual consolidation definition into a local environment and uses one synthetic tracking issue with all other categories clear. Result: NULL (`is.null(result)` TRUE), R exit 0, with the existing locale warnings. [F02/EXAMPLE.md](F02/EXAMPLE.md) and [F02/minimal-example.log](F02/minimal-example.log) preserve the command and output. No F-02 source fix, formal regression test, monthly report, operational CSV write or service operation was executed. Only verification artifacts were added/updated.

## F-02 approved preservation correction

The user then explicitly approved preserving the accumulated list. Current baseline was `923b0f70f57385a9c7757b0becafd0ae2bf08dae` on dev, containing the user's F-01 commit; existing F-02 example/document changes were preserved. Only one production line was changed, from `return()` to `return(unresolvedList)` in the empty-category branch.

Before source/test edits, 231 tracked package files were copied to a new temporary source directory, excluding ignored private configuration. The existing F01/run_tests.R runner was reused without modification. Existing suite baseline had the two known F-16 file-level errors. New F-02 tests against original source produced ten behavioral assertion failures plus an all-six positive-control pass; the reporting-limit warning is retained. After correction, all five test blocks / 11 assertions pass. The broader suite has the same two F-16 errors and no other test failures. The original example now retains one tracking row and returns a tibble rather than NULL.

Two separate temporary mutations (original empty return; replacing rather than appending new records) were detected by exactly the expected behavioral assertions. The fixed shared source hash was unchanged during mutation testing; `finally` restored the isolated source, whose hash matches the shared corrected file. Restored source built successfully with R CMD build, vignette/manual generation disabled. Initial build launch was blocked by sandbox working-directory access before R started; required approval allowed the rerun, which exited 0. R locale/dependency warnings remain visible in logs.

Exact commands, source-copy path, test design, scope and review: [F02/RESOLUTION.md](F02/RESOLUTION.md). Raw logs, [MUTATIONS.csv](F02/MUTATIONS.csv) and [RESTORATION_HASHES.txt](F02/RESTORATION_HASHES.txt) are in F02/. No existing test expectation or duplicate/status policy was changed, and no dependency was added. No credential, monthly report, production CSV or external service was used. No full R CMD check or coverage percentage is claimed. The new test file and six protocol evidence artifacts were updated for the approved requirement.

Final F-02 artifact checks: `git diff --check` returned 0; the production diff is exactly one changed line. All relative verification Markdown links resolve; TRACEABILITY.csv parses to three F-01 rows and five F-02 rows. The restored temporary source still matches the fixed workspace hash after build. Independent final code/test/evidence review found no blocking issue; a historical wording ambiguity was corrected without changing code or expectations.

## F-03 approved incomplete-month and console correction

Baseline `3a0a2a53fbd85b16967c54346440fc24315bd69f` on dev contains the user's F-02 commit; working tree was initially clean. An isolated copy of 232 tracked package files excluded ignored private config. Existing full-suite baseline reproduced the same two F-16 errors.

New independent failure/retry tests first exposed five runtime errors at the pre-existing invalid dplyr::nrow guard. That prerequisite defect was reported and corrected to base nrow. A subsequent pre-completion-gate run reproduced false completion, missing console summary and suppressed retries. A lazy-evaluation observation flaw in the test helper was corrected with force(messages) before log comparison, retaining earlier diagnostics. A temporary max-failure runner experiment was discarded; final checks reuse F01/run_tests.R. The corrected semantic diagnostic reports ten assertions failing and the default reporting limit; it is not counted as a full successful control run.

After implementing failure collection/console summary/no-log gate, all five new cases / 41 assertions pass. The broader suite still has exactly two F-16 private-file errors. The existing recorded-fixture expectation was revised under the user's rule: no completion row for failed empty-history requests, while existing 16-file/name/schema/error-CSV assertions remain. Its isolated offline execution passes two blocks / 23 assertions. That check used a synthetic temporary DCF file (removed on exit) and explicitly attached lubridate for the separate F-17 assumption; neither private production config nor live APIs were used.

Four separate temporary mutations (gate bypass, ignored daily failures, ignored hourly failures, suppressed message) fail exactly the expected behavioral assertions. Fixed shared-source hashes stayed unchanged during experiments and the copy was restored in finally. Roxygen regenerated only save_purpleAir_to_csv.Rd in the copy; the target page was copied back. The restored subset package build completed with exit 0 after required sandbox approval. Synthetic fixture config was confirmed absent before build. Existing locale/dependency warnings remain recorded.

Commands, exact phase interpretation, limits, source-copy path and review: [F03/RESOLUTION.md](F03/RESOLUTION.md). Raw logs, [MUTATIONS.csv](F03/MUTATIONS.csv) and restoration hashes are in F03/. No historical user log was edited and no successful-empty-history, zero-sensor, historical repair or incremental-retry policy was introduced. No dependency addition, full R CMD check, code/branch coverage percentage or live service recovery is claimed.

Final F-03 checks: git diff --check returned 0. All relative verification Markdown links resolve. TRACEABILITY.csv has 3 F-01, 5 F-02 and 6 F-03 mappings. Log-summary counts confirm 41 new and 23 recorded-fixture passing assertions, four detected mutants, and the same 2/2 F-16 errors before/after. [FINAL_FILE_HASHES.csv](F03/FINAL_FILE_HASHES.csv) confirms source, generated Rd and both affected test files match the verified isolated copy; synthetic fixture config is absent. Independent final consistency review found no required code/test/evidence issue. Existing Git LF/CRLF notices do not indicate diff-check failures.

## F-04 requested records-folder example

Baseline `dcc6e167de084e291c2ec392bc58cb00ceb3cf01` contains the user's committed F-03 fix; initial worktree was clean. Executed `Rscript --vanilla verification/F04/minimal_example.R` with explicit R 4.4.2 binary from repository root. The script creates two real synthetic workbooks, sets the child-process records environment to A, supplies B to the actual downloader, and lets the real validations/readers execute. Result: B validation TRUE, selected sensor 555001 from A, exit 0 after a deliberate metadata-boundary stop before HTTP/export setup. Existing locale warnings/setup chatter remain in [F04/minimal-example.log](F04/minimal-example.log). No production source/data, real credential/config, API or sensor export was used/changed. Only temporary scaffolding and verification evidence were written. F-04 decision remains pending; no formal regression/full suite was added/run for this example.

## F-04A approved records-folder propagation

The user then approved downstream records_folder arguments defaulting to RECORDS_ROOT_FOLDER when omitted. Baseline remains dcc6e167; pre-existing four evidence-document changes and F04 example artifacts were preserved. Before source edits, 233 tracked package files were copied into a new isolated directory excluding private config. Existing suite baseline had the two F-16 errors.

Seven R files were coordinated: three workbook helpers, Clarity reference splitter, both downloads, three analysis entry points and both reports. New params are appended and existing report records_root_folder names retained. Reports' temporary global environment mutation was removed. Three legacy helper-test doubles now accept forwarded arguments, with no expected output changes. New A/B tests run against original copied source report ten API/routing/state failures (reporting cap retained); fixed code passes eight cases / 44 assertions. Original example-after selects B's 555002.

Ordinary full-suite after run retains the same two F-16 errors. Both recorded Clarity/PurpleAir workflows pass offline using explicit synthetic config only in the copy and lubridate attachment for F-17; the config is removed on exit and verified absent before build. Eight individual isolated mutations are detected by expected core assertions; reported detecting-test lists may be capped. All seven fixed source hashes remain unchanged during mutation experiments and restored copy hashes match. Roxygen regenerates seven intended Rd pages; only those pages are copied back. Restored subset R CMD build exits 0 with startup files disabled and required temporary-directory approval.

Full commands, copy path, decisions and limits: [F04/RESOLUTION.md](F04/RESOLUTION.md). No live service, production data write, actual credential/private config, dependency addition, full R CMD check or coverage percentage was used/claimed. Report tests stop at first metadata read; late reads are inspected, full PDFs unexecuted. This resolves F-04A only; F-04B archive/upload/Qualtrics roots remain pending and untouched.

Final F-04A checks: git diff --check returned 0. All relative verification Markdown links resolve; TRACEABILITY.csv has 3/5/6/8 rows for F-01/F-02/F-03/F-04A. Log summaries confirm 44 passing new assertions, eight detected mutants and two unchanged F-16 errors before/after. [FINAL_FILE_HASHES.csv](F04/FINAL_FILE_HASHES.csv) confirms all 16 affected source/test/Rd files match the verified isolated copy; synthetic configuration is absent. Independent final code/test/evidence review found no blocking issue. Git LF/CRLF notices are recorded as formatting notices, not failed checks.

## F-16 approved test-setup cleanup

Baseline c023449204858105c76921b87f0d1d3101826376 includes the user's F-04A commit; worktree initially clean. Before edits, copied 234 tracked package paths into an isolated temporary tree, excluding private config. Existing F01/run_tests.R under Rscript --vanilla reproduced precisely two read.dcf setup errors, exit 1. Confirmed env_path/envs have no consumers in either downloader test; removed only assignments/comment/blank line (eight deleted lines total).

Copied the two changed test files into the same isolated tree and reran the full suite with the same runner/command: exit 0. Both recorded download workflows execute and pass. No synthetic DCF or extra lubridate attachment was supplied by this runner. R locale and dependency-build-version warnings remain in raw logs. F-17 did not fail in this run and remains unresolved separately.

Get-FileHash SHA256 confirms both changed files match the executed copy; Test-Path confirms inst/extdata/.RExtEnvTest remains absent there. [F16/FINAL_FILE_HASHES.csv](F16/FINAL_FILE_HASHES.csv) preserves the hashes. Independent read-only five-axis code/test review found no blocking issue: dummy credentials, mocks and assertions are unchanged; the baseline itself supplies direct regression sensitivity. No production change, new test/dependency, package build, full R CMD check, coverage measurement or service operation was needed/performed. Commands, logs, decisions and limitations are in [F16/RESOLUTION.md](F16/RESOLUTION.md). F-04B remains pending.

Final artifact checks: git diff --check exits 0 (existing LF/CRLF notices only); no env_path/envs/private-file references remain in either corrected test. All relative verification Markdown links resolve. TRACEABILITY.csv parses to 3/5/6/8/2 rows for F-01/F-02/F-03/F-04A/F-16 respectively. Earlier phase logs and findings remain historical; the latest report/status records F-16 resolved and the full suite passing with warnings.

## F-05 discussion intake

The user requested the next finding. Baseline 26c4f52235772e2c78693d18d0452f3b9495a102; initial worktree clean. Read governing instructions, existing documentary evidence and current helper/report/template path. Re-opened the public Clarity v2 metrics dictionary, which documents Celsius for hourly and daily internal temperature. Independent read-only review confirms no conversion before screening/plotting, numeric default 140 and Fahrenheit plot label. Recorded arithmetic implications and the draft-threshold authority uncertainty in [F05/DISCUSSION.md](F05/DISCUSSION.md). The plot range 0–135 remains a separate limitation relevant to either proposed correction. No runtime example/test suite/PDF/service operation or production/test-code edit was performed. Decision pending; F-04B remains pending separately.

## F-05 approved Celsius implementation and verification

The user selected Celsius after the offered Clarity/60-degree alternative. Baseline remains 26c4f52; three pre-existing evidence-document edits and the F05 discussion artifacts were preserved. Copied 240 tracked package/template paths to a fresh temporary tree, including data-raw for actual template verification and excluding ignored private config. Existing full suite passes before edits. Recorded requirement and independent test design before production changes. New four-case tests against original source fail four assertions: both raw/value default thresholds, Fahrenheit label and clipped plot values. Explicit threshold/pollutant controls already pass.

Changed Clarity default to 60, documented Celsius values/overrides, corrected template label and used automatic limits only for temperature. Other series retain their numeric bounds via YLimits. All four cases / ten assertions then pass. One Rd page regenerated in the isolated tree and copied back; sessionInfo records runtime/dependency versions. Initial inline generation lost native-command quote syntax (object rd not found); preserved documentation-command-error.log, then used the persistent R generation helper successfully. An attempted PowerShell mutation driver was blocked by local unsigned-script policy before mutation; removed that unrun file and used the native R driver without changing policy.

Four individual isolated mutations (140 cutoff, inclusive comparison, Fahrenheit label, fixed plot limits) all fail expected behavioral assertions; exact expected/actual cases are in F05/MUTATIONS.csv. The R driver restores original bytes in finally after each experiment. Final SHA-256 comparisons confirm both restored source assets and all four affected source/template/Rd/test files match the workspace. tools::checkRd reports no issues. The ordinary full suite rerun after restoration passes, with no skipped F05 template case and existing warnings. No live service, real credential/private config, archive conversion or production-data write occurred.

An independent tests-first five-axis review found no blocking code/test issue. It caught an erroneous F-09 reference in the new plot-limit discussion/requirement wording; that reference was removed because F-09 concerns setup/configuration, not this plot. [F05/RESOLUTION.md](F05/RESOLUTION.md) records exact commands, logs, scope and limits. F-05 is resolved within the approved Clarity Celsius behavior; full PDF generation, new package build, full R CMD check and coverage measurement were not performed. F-17/F-18 and F-04B remain separate open items.

Final checks: git diff --check exits 0 with existing LF/CRLF notices only; all relative verification Markdown links resolve. TRACEABILITY.csv parses to 3/5/6/8/2/4 mappings for F-01/F-02/F-03/F-04A/F-16/F-05. Recomputed all four workspace/source-copy SHA-256 values match the recorded verified hashes, and private DCF remains absent. Independent final evidence/status review found no material inconsistency. No production/test file changed after the passing runs and recorded hashes.

## End-of-day handoff

The user requested stopping for the day and saving context for a new session. Confirmed HEAD 14153816daedbca2f228c15d69652997ccec3035 (Fix F05) and a clean worktree before handoff edits. Created [SESSION_HANDOFF.md](SESSION_HANDOFF.md) with approved decisions, exact evidence locations, current green-suite limits, the unresolved F-04B branch, expected next F-06 discussion, safe R/Git commands and environment pitfalls. Added a link from the verification report. No finding implementation, service operation or new test run was performed for this documentation-only handoff. No commit was made by the agent.

## F-06 field recognition and verification

On 2026-12-11 (America/New_York), a synthetic example reproduced the threshold mismatch in the helper and extracted report summary. The user approved recognizing the actual Clarity humidity field. On baseline `1415381`, the full suite passed in a temporary copy of 241 tracked package and template paths. New tests against that copy reproduced two assertion failures for the default and explicit humidity thresholds.

After updating the field match, the three humidity regression cases passed with four assertions, and the sample report summary changed from four outliers to two. Both isolated mutations produced the expected failures. The full suite passed after restoring the helper. The tested helper and test file match workspace SHA-256 hashes. The runs used R 4.4.2 and recorded the existing locale and dependency-version warnings. [Commands and evidence](F06/RESOLUTION.md).

## F-07 Clarity historical report diagnostics

On 2026-12-11 (America/New_York), the original historical retrieval behavior was reproduced with mocked responses. The user preserved the first-file policy and authorized the polling-guide note, warning for additional URLs, and clear retrieval errors. The existing suite passed at `cf59390` in a temporary copy of 242 tracked files. The new regressions reproduced missing diagnostics on the original source.

The corrected helper passed seven cases and 26 assertions. The third mutation produced the intended diagnostic mismatch as a test error. The initial mutation driver only counted failure headings, so it was updated to count both error and failure headings for the target test file. All three mutations were detected on rerun, and the full suite passed after byte restoration. Roxygen regenerated the three changed help pages, which passed `tools::checkRd`. The five verified file hashes match the workspace. [Commands and evidence](F07/RESOLUTION.md).

## F-08 Qualtrics send routing

On 2026-12-11 (America/New_York), offline request capture confirmed the USF endpoint overrode the caller's host. The user approved forwarding `base_url` throughout the send workflow, with the USF default. The existing full suite passed in an isolated 243-file source copy at `b93c703`. The new cases exposed the routing discrepancies and a reminder log lookup that selected columns with a row predicate.

The corrected code passed five cases and 11 assertions. All four mutations were detected, and the full suite passed after restoration. Five regenerated Rd files passed `tools::checkRd`. The eleven verified file hashes match the workspace. The tests captured requests locally using dummy credentials and synthetic contacts. [Commands and evidence](F08/RESOLUTION.md).

## F-09 Preserve settings and collect the SMTP sender

At baseline `fcd621e`, a development-mode setup run replaced a synthetic environment file and prompted only for the SMTP API key. The existing suite passed in an isolated copy of 244 tracked files. The user chose confirmation for existing settings and sender collection with setup guidance.

The corrected setup passed six cases and 27 assertions. Failed-save and concurrent-edit scenarios preserved the existing file. All four isolated mutations were detected, and the full suite passed after restoration. The regenerated setup help page passed `tools::checkRd`. All three verified file hashes match the workspace. [Commands and evidence](F09/RESOLUTION.md).

## F-10 Exactly 75% completeness

Read the local SOP paragraphs and exercised the original Clarity and PurpleAir template helpers at `3d694e4`. The original templates produced red backgrounds for a missing-only record with 540 of 720 hours present. The user approved the SOP's inclusive yellow boundary.

The existing suite passed in a temporary source copy of 245 tracked package and template paths. Four new cases reproduced errors in the original templates, then passed after correction. Both recent and archived cells were yellow at 540 hours and red at 539 in the corrected 720-hour example. The tests detected four isolated mutations. The full suite passed after restoring the original bytes in the tested copy, with the source templates present. [Commands and evidence](F10/RESOLUTION.md).

## F-11 SOP version 4

UTF-8 extraction recovered the draft's inclusive trend threshold and microgram units. The original helpers executed the synthetic cases and confirmed the trend boundary, flat-run duration, and spike cutoff. The user approved those rules for a separate v4 SOP and requested a versioning instruction in `AGENT.md`.

Compared DOCX contents between v3 and v4. Changes were confined to the header and eight body paragraphs. The superscript cubic-meter formatting was verified in both spike rules. Both versions opened using `officer::read_docx()` and produced the same metadata namespace warning. The v3 file retained its SHA-256 hash. [F11/RESOLUTION.md](F11/RESOLUTION.md).

## F-12 Reference annotations and NO2 labels

EPA's NAAQS table establishes the 24-hour averaging period for the 35 µg/m³ PM2.5 reference. At `1039005`, the existing suite passed in a fresh copy of 246 tracked package and template paths. The user approved keeping the line across plot types, adding a reference-only caption, and correcting the NO2 template's two hourly labels.

Five cases and 23 assertions passed against the corrected source. A narrow PDF test exposed a micro-symbol encoding issue in the plotmath annotation. Using the plotmath symbol produced the correct microgram text in the extracted PDF, alongside the reference-only caption. All five isolated mutations were detected, and the full suite passed after restoration. [Commands and evidence](F12/RESOLUTION.md).

## F-13 Cutoff disclosure

On 2026-12-11 (America/New_York), the pre-change suite passed on a tracked copy at `d737d26`. The F-13 regression suite exercised both templates, cutoff equality, original timestamps, grouped plot layouts and a table with every value above the cutoff. The corrected source passed six cases and detected three isolated mutations. The full suite passed after restoration. Both synthetic PDF reports rendered with TinyTeX outside the sandbox. The knitted reports contained all independently counted warning entries. [Commands and evidence](F13/RESOLUTION.md).

## F-13 Plot range

The pre-change suite passed on a tracked copy at `147e8dc`. The corrected source passed nine cases and detected four temporary mutations. The full test suite passed after restoration, and Roxygen and `tools::checkRd()` passed. Both synthetic PDF reports rendered. The knitted report files contained the 134 and 325 expected timestamped entries and both threshold headings. [Commands and evidence](F13/RESOLUTION.md#limit-the-plot-display-to-60).

## F-13 Report timezone

The baseline included the previously approved plot changes in the worktree. Seven timezone cases passed in the corrected source. Both analysis templates and both instant templates knitted with synthetic inputs. The instant entry point tests captured provider UTC bounds for the local March reporting month and verified the differently timed status and archive entries. Three isolated mutations were detected and restored. [Commands and evidence](F13/RESOLUTION.md#choose-the-report-timezone).

## F-13 Calibrated-only reference monitors

The baseline passed at `639761c`. Four reference-series cases passed on the corrected source, and three isolated mutations were detected and restored. Both analytical reports knitted with synthetic reference data containing a missing raw field and a seeded unexpected raw value. The introduction note appeared in both reports. The full suite and the two generated help checks passed. [Evidence](F13/RESOLUTION.md#report-reference-monitors-as-calibrated).

## F-14 Archived completeness

The baseline passed on a tracked copy at `8f29371`. Both instant report workflows initially reported 99.60% missing for a synthetic UTC March archive with one observed hour, a duplicate, and a row from April. The corrected workflows report 99.87% missing. The duplicate edge case and other archive regressions passed, all four isolated mutations were detected, and the full suite passed after restoration. [Evidence](F14/RESOLUTION.md).

## F-15 PurpleAir ID range

The baseline passed at `31e9f3c`. The new regressions exposed workbook, archive and instant report ID inconsistencies. Three corrected cases and 15 assertions passed. All three isolated mutations were detected and the full suite passed after restoration. The three regenerated help topics passed `checkRd()`. The revised SOP opened and its content comparison passed. [Evidence](F15/RESOLUTION.md).

The ALT-CF3 note appeared immediately below the calibrated daily PM2.5 statistics heading in Pandoc HTML. Both links were present in HTML and LaTeX. The local TinyTeX path error stopped PDF compilation. [Knit check](F15/alt-report-knit.log) and [PDF log](F15/alt-report-render.log).

## F-17 Dependency lookup

The full suite passed at `2bd7967`. Separate clean-session probes reproduced the missing numeric month method, CSV writer and report formula function. After correction the Qualtrics helper reached the intercepted POST, all three archive filenames matched April 2026, both instant-report templates applied the expected colors, and the monthly and analytical reports knitted. The final static audit, full suite, installation and build passed. [Evidence and reproduction commands](F17/RESOLUTION.md).

The R 4.4.2 minimum was declared after the user approved it. The dependency scan found zero missing packages and zero conflicts, and installation and the full test suite passed on the minimum version. The decision is recorded in a separate text note and the draft PDF matched its tracked copy. [Minimum R verification](F17/RESOLUTION.md#declare-r-442-as-the-package-minimum).

## F-18 Report template packaging

The installed baseline reported all six template paths missing outside the checkout. Four regressions passed after the fix, and a mutation restoring bundled-only lookup failed the override test. The built package included all six templates. The installed analysis smoke test rendered to HTML outside the library and also exercised a configured PM2.5 override. The six generated help topics and the full suite passed. [Evidence](F18/RESOLUTION.md).

## F-19 SMTP2GO recipients

Offline requests reproduced the scalar attachment recipient and nested plain-email recipients. With normalization at the shared request boundary, both helpers sent flat arrays. The new regression passed for one recipient, two recipients, and a named vector. It detected the isolated mutation, and the full suite passed after restoration. [Evidence](F19/RESOLUTION.md).

The HTTP 200 probe reproduced `SendReport` entries on partial and complete SMTP2GO rejection. After correction, both workflows raised errors with the accepted and failed counts and preserved the scratch logs. The full-acceptance control still logged the send. The focused and full suites, both help topics, and the build passed. [Response verification](F19/RESOLUTION.md#handle-processing-failures-in-http-200-responses).

## F-20 Report send logs

The original weekly and monthly reports added `SendReport` after a PDF-only run and skipped later email calls for those periods. The corrected workflows require confirmed acceptance before logging. The two regressions covered PDF-only, accepted, rejected, and unconfirmed runs. The offline rerun test confirmed that PDF-only runs preserve eligibility and accepted sends retain duplicate prevention. The full suite and package build passed after restoration of the isolated mutation. [Evidence](F20/RESOLUTION.md).
