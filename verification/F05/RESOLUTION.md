# Keep Clarity temperature screening and reports in Celsius

Date: 2026-12-10 (America/New_York). Requirement: REQ-F05-001. Baseline: `26c4f52235772e2c78693d18d0452f3b9495a102`, containing the user's F-16 commit. Pre-existing F-05 discussion artifacts and three modified verification documents were preserved.

## Decision and change

The user chose: "Ah... okey. Keep everything in Celsius for consistency", following the offered Clarity Celsius/60-degree alternative. This establishes the bounded Clarity unit decision; it does not establish a new physiological/scientific malfunction limit beyond the discussed threshold or change PurpleAir's separate provider contract.

- `R/Report_HelperClarity.R`: default temperature spike cutoff is 60 degrees C, equivalent to 140 degrees F. Comparison remains strictly greater than the cutoff. Documentation explicitly requires Celsius measurements and Celsius threshold overrides. Values are not converted.
- `data-raw/Report_ClarityTemplate.Rmd`: temperature graph label is degrees C. Temperature limits follow the data, keeping negative and high readings visible for review. Other series keep their previous numeric bounds through a shared YLimits vector.
- `man/test_sensor_malfunction_result_report_clarity.Rd`: regenerated from roxygen comments, including the new default and unit contract.

No archive/data conversion, dependency addition or existing test-expectation change was made. Screening flags still prompt review; they do not establish that unusual measurements are invalid.

## Independent tests and executed results

The new `tests/testthat/test-Clarity_Temperature.R` contains four cases / ten assertions. Expected spike values are hand-specified. The conversion identity 140 degrees F = 60 degrees C supplies the threshold oracle; expected values are never computed with production code.

| Execution | Result | Evidence |
| --- | --- | --- |
| Existing full suite before changes | Exit 0, with existing warnings | [baseline-suite.log](baseline-suite.log) |
| New tests against original source | Four behavioral failures: raw/value cutoff, Fahrenheit label and clipped values; no setup errors/skips | [regression-before.log](regression-before.log) |
| New tests after correction | Four cases / ten assertions pass, exit 0 | [regression-after.log](regression-after.log) |
| Full suite after restoration | All cases pass, exit 0; temperature template case executes without skipping | [after-suite.log](after-suite.log) |
| Documentation generation | One Rd page regenerated; exit 0; session/dependency versions recorded | [documentation-generation.log](documentation-generation.log) |
| Generated Rd check | tools::checkRd reports no issues, exit 0 | [documentation-check.log](documentation-check.log) |

TC-F05-001 covers raw/value metric names with -5, 25, 59.9, 60, 60.1, 70 and NA; only 60.1 and 70 are spikes, and the input remains unchanged. TC-F05-002 checks an explicit 50 degrees C cutoff. TC-F05-003 keeps existing PM/NO2 thresholds as regression controls, without independently approving their scientific values. TC-F05-004 extracts the actual template functions and temperature-plot assignment, then checks its Celsius label, unchanged values and built ggplot layer for -5, 25, 60, 70 and 160. It does not render a PDF or run unrelated report chunks.

The template-only case explicitly skips when the repository template is absent in an installed/check layout; helper tests still run. The verified copy includes data-raw and neither targeted nor full-suite runs skip this case. No extra library attachment was added to conceal F-17.

## Sensitivity and restoration

| Mutation | Defect | Actual detecting cases |
| --- | --- | --- |
| M-F05-001 | Restore numeric cutoff 140 | TC-F05-001 |
| M-F05-002 | Change strict > to >= | TC-F05-001, TC-F05-002, TC-F05-003 |
| M-F05-003 | Restore Fahrenheit label | TC-F05-004 |
| M-F05-004 | Restore temperature limits 0 to 135 | TC-F05-004 |

All four mutations exit 1 through behavioral assertion failures, not setup/compilation errors. No survivors/equivalent mutants were observed in this set. [MUTATIONS.csv](MUTATIONS.csv) records exact changes and logs; [run_mutations.R](run_mutations.R) uses tryCatch/finally to restore the original bytes after each isolated experiment. [RESTORATION_HASHES.csv](RESTORATION_HASHES.csv) confirms corrected helper/template hashes match the restored copy. [FINAL_FILE_HASHES.csv](FINAL_FILE_HASHES.csv) confirms all four affected source/template/Rd/test files match the executed copy.

## Reproduction and limits

Copied 240 tracked package/template paths into a fresh temporary source tree, excluding ignored private configuration; [BASELINE_COPY_FILES.txt](BASELINE_COPY_FILES.txt) records the selection. Unlike earlier subset copies, this includes tracked data-raw templates so the actual template check executes. The new test and corrected files were copied into that tree for their respective phases. Commands from repository root:

```powershell
$f05Copy = 'C:\Users\ACCOUN~2\AppData\Local\Temp\CoAirSensor-F05-8a680de149fd495f942ce9b052d1477e'
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $f05Copy
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F01/run_tests.R $f05Copy '^Clarity_Temperature$'
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F05/generate_documentation.R $f05Copy
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla verification/F05/run_mutations.R $f05Copy
& 'C:\Program Files\R\R-4.4.2\bin\Rscript.exe' --vanilla -e 'stopifnot(length(tools::checkRd(commandArgs(TRUE)[1])) == 0L)' (Join-Path $f05Copy 'man/test_sensor_malfunction_result_report_clarity.Rd')
```

The first two commands ran before/after the relevant changes. The final ordinary full-suite run followed mutation restoration. An initial inline documentation command lost its quoted rd argument at the PowerShell/native boundary and failed before generation; [documentation-command-error.log](documentation-command-error.log) is retained. A first PowerShell mutation-driver launch was blocked by the local unsigned-script policy before any mutation executed. That unrun driver was removed; the recorded experiments use the R driver above. No shell/system policy was changed.

R 4.4.2 on Windows reports the existing C.UTF-8 locale and dependency-build-version warnings. No live API, real credential/private config, production workbook write or full report/PDF rendering was used. No fresh package build, full R CMD check, code/branch coverage percentage or repository-wide scientific correctness is claimed. The template asset packaging concern F-18 and namespace/runtime concern F-17 remain open. The Celsius change addresses the temperature plot limits only; other plots are outside this scope. F-04B remains pending separately.

Final artifact checks: git diff --check passes; all relative verification Markdown links resolve; the traceability CSV has four F-05 mappings. Independent final code/test/evidence review found no blocking issue. Recomputed hashes still match the executed copy.

Status: **F-05 resolved within the approved and executed Clarity Celsius scope**.
