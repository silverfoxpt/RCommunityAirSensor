# Preserve setup settings and collect the SMTP sender

The user approved preserving existing configuration, confirming each replacement, and collecting the sender address when SMTP is selected. Setup now reads the existing environment file and uses the last assignment for each key. Missing keys are added. Changing an existing value requires confirmation by key name. Declined values, skipped settings, comments, and existing values for generated defaults are preserved. [Original discussion](DISCUSSION.md).

When a folder path change is declined, setup skips provisioning for that path. An entered path with the same existing value can still be provisioned. Config changes are staged in the destination directory before replacing the file. A file change detected during setup or a failed save stops folder and workbook creation.

The SMTP section collects both `SMTP_API` and `SMTP_SENDER`. The prompts explain how to create an API key with email sending enabled and how to verify a sender address or domain. [SMTP2GO API keys](https://support.smtp2go.com/hc/en-gb/articles/20733554340249-API-Keys) and [verified senders](https://support.smtp2go.com/hc/en-gb/articles/9150216032537-Verified-Senders-Sender-Domain-vs-Single-Sender-Emails).

## Verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing full suite at `fcd621e` | Passed in a temporary copy of 244 tracked files | [Baseline](baseline-suite.log) |
| New regressions against baseline | Failed on configuration loss, absent prompts and lack of safe save handling | [Before](regression-before.log) |
| New regressions after correction | Six cases and 27 assertions passed | [After](regression-after.log) |
| Four isolated mutations | All detected by the regressions | [Mutation run](mutation-run.log) |
| Generated help page | Roxygen regeneration and `tools::checkRd` passed | [Generation](documentation-generation.log), [check](documentation-check.log) |
| Full suite after mutation restoration | Passed with existing locale and dependency-version warnings | [Full suite](after-suite.log), [verified hashes](FINAL_FILE_HASHES.csv) |

The tests exercised `setup_helper(testing = TRUE)` on synthetic temporary files. Folder and workbook creation were mocked to capture their arguments. Verification covered local settings and prompts.

## Reproduction

Create a temporary source copy using `git ls-files -- DESCRIPTION NAMESPACE LICENSE R man tests inst data-raw`. Add the new setup test to the original copy to reproduce the failures. Copy the corrected `R/userSetupHelper.R` for the positive and mutation runs, then run the full suite after restoration.

```powershell
# Set $f09SourceRoot to the temporary package source copy.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f09SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f09SourceRoot '^Setup_Environment$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F05/generate_documentation.R $f09SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F09/run_mutations.R $f09SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla -e 'stopifnot(length(tools::checkRd(commandArgs(TRUE)[1])) == 0L)' man/setup_helper.Rd
```
