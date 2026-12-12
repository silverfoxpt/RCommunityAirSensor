# Resolve package dependencies in fresh R sessions

The Qualtrics distribution helper and three archive writers use `lubridate::period(months = 1)`. Package functions call the `utils` and `stats` functions they use by namespace, including CSV reads and writes, statistics, and naming vectors. The two instant-report templates qualify the formula constructor, and the monthly Qualtrics template qualifies its column selector. `DESCRIPTION` declares the standard namespaces used directly and lists `tibble` once. The F-08 tests no longer preload lubridate. [Discussion](DISCUSSION.md).

| Check | Result | Evidence |
| --- | --- | --- |
| Direct Qualtrics distribution | The installed baseline failed before the first request. The corrected helper reached one intercepted POST without lubridate previously loaded. | [Baseline](clean-session.log) and [corrected](clean-session-after.log) |
| Archive file dates and standard-library calls | All three writers produced the expected April 2026 filenames. CSV creation, survey choice naming and PM2.5 quartiles passed in a session started with `--default-packages=NULL`. | [Clean-session probes](clean-session-after.log) |
| Report dependencies | Both instant-report templates returned the expected colors. The monthly Qualtrics report knitted and included the synthetic tracking detail and follow-up. Both analysis templates also knitted successfully. | [Report checks](report-dependencies.log) and [analysis check](analysis-knit.log) |
| Static dependency audit | The installed functions and R chunks in the report templates and vignette had zero unresolved function calls, bare numeric `months()` calls, undeclared namespaces or missing exports in the audit. | [Audit](dependency-audit.log) |
| Full test suite | Passed at baseline `2bd7967` and with the final changes, with existing warnings. | [Baseline](baseline-suite.log) and [corrected](after-suite.log) |
| Package installation and build | Both completed from the tracked-only scratch source with the corrections overlaid. | [Install](install.log) and [build](build.log) |

The baseline checks reproduced the missing month method, CSV writer and formula bindings. The corrected report checks exercised rendering through the knitted output on R 4.4.2.

The first scratch copy included the ignored private test configuration. Both temporary copies were removed and their absence verified. The source installation, build and final tests used a fresh copy made from tracked files.

## Reproduce the corrected checks

Install the corrected source from a tracked-only scratch copy into a temporary library. Set `$f17Source` to that package source, `$f17Library` to the library, and `$f17Pandoc` to the directory containing Pandoc.

```powershell
$rscript = 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe'
& $rscript --vanilla --default-packages=NULL verification/F17/check_clean_session.R $f17Library qualtrics-fixed
& $rscript --vanilla --default-packages=NULL verification/F17/check_clean_session.R $f17Library archives
& $rscript --vanilla --default-packages=NULL verification/F17/check_clean_session.R $f17Library standard-library
& $rscript --vanilla --default-packages=NULL verification/F17/check_report_dependencies.R $f17Library $f17Source $f17Pandoc
& $rscript --vanilla verification/F17/audit_dependencies.R . $f17Library
& $rscript --vanilla verification/F01/run_tests.R $f17Source
```

## Declare R 4.4.2 as the package minimum

On December 11, 2026, the user selected R 4.4.2 as the package baseline. `DESCRIPTION` declares `R (>= 4.4.2)`. The separate text note records the decision for the manuscript. The manuscript PDF matched its tracked copy after verification. [Decision note](<../../human_doc/CoAirSensor minimum R version.txt>).

TC-F17-006 compared the declared R requirements and package version constraints with the installed versions. The scan checked 748 dependency declarations across 138 runtime dependencies and 13 additional test and development dependencies on R 4.4.2. It found zero missing packages and zero version conflicts. The package installed from a tracked-only source copy and the full test suite passed on the approved baseline with existing warnings. [Audit script](check_dependency_versions.R), [audit output](dependency-versions-4.4.2.log), [installation](minimum-r-install.log), and [full suite](minimum-r-suite.log).
