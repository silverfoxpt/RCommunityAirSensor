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
