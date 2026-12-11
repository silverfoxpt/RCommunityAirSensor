# Clarity historical report diagnostics

On 2026-12-11 (America/New_York), the user confirmed that the first download URL is intended. Both retrieval helpers now print a link to the Clarity polling guide when a download URL is ready. If the response contains multiple URLs, they warn and use the first file.

The polling helper identifies provider failures, includes the provider's reason when available, and reports exhaustion after 50 status checks. Retrieval also reports invalid status responses, failed status requests, missing report IDs or URLs, and CSV download errors. Errors propagate to the monthly caller before it can write a completion row. [User decision and original reproduction](DISCUSSION.md).

## Verified results

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at baseline `cf59390` | Passed in a temporary copy of 242 tracked package and template files | [Baseline](baseline-suite.log) |
| New regressions against baseline | Failed on missing messages and incorrect errors | [Before](regression-before.log) |
| New regressions after correction | Seven cases and 26 assertions passed, including a monthly failure and retry | [After](regression-after.log) |
| Three isolated mutations | Tests detected a missing extra-URL warning, a missing timeout error, and omitted provider failure detail | [Mutation run](mutation-run.log) |
| Three generated help pages | Regeneration and `tools::checkRd` passed | [Generation](documentation-generation.log), [checks](documentation-check.log) |
| Full suite after restoration | Passed, including the existing recorded Clarity downloader workflow | [Full suite](after-suite.log), [verified hashes](FINAL_FILE_HASHES.csv) |

Runs used R 4.4.2 with the existing locale and package-build-version warnings. The new cases mock Clarity responses and file contents. The monthly failure test uses a temporary completion log. Live requests and PDF rendering were outside the verification scope.

## Reproduction

Create a temporary source copy of the paths listed by `git ls-files -- DESCRIPTION NAMESPACE LICENSE R man tests inst data-raw`. The baseline suite uses the original copy. Add `test-Clarity_HistoricalReport.R` to reproduce the original failures, then copy the corrected `R/Download_HelperClarity.R` for later runs. Execute the full suite after the mutation driver restores the helper.

```powershell
# Set $f07SourceRoot to the temporary package source copy.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f07SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f07SourceRoot '^Clarity_HistoricalReport$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F05/generate_documentation.R $f07SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F07/run_mutations.R $f07SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla -e 'for (file in commandArgs(TRUE)) stopifnot(length(tools::checkRd(file)) == 0L)' man/clarity_get_organization_data.Rd man/clarity_get_single_device_data.Rd man/clarity_poll_report_status.Rd
```
