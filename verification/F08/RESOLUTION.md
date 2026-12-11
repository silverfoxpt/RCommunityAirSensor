# Honor the selected Qualtrics host in send workflows

On 2026-12-11 (America/New_York), the user approved using `base_url` for distribution and forwarding it through the send workflows, with `https://usf.az1.qualtrics.com` as the default. The weekly survey, monthly survey and weekly reminder now pass one host to mailing-list creation, contact addition and distribution. New optional arguments are at the end of their signatures, preserving positional calls. [Original discussion](DISCUSSION.md).

The weekly reminder also needed a correction to its log lookup. The original subscript selected columns using a row predicate, so a normal weekly log could fail before request construction. The corrected subscript selects the current week's response rows and supplies that week's response file to participant lookup.

## Verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing full suite | Passed at `b93c703` in a temporary copy of 243 tracked package and template files | [Baseline](baseline-suite.log) |
| New cases against original source | Exposed the ignored distribution argument, missing downstream arguments and incorrect reminder lookup | [Before](regression-before.log) |
| New cases after correction | Five cases and 11 assertions passed, with actual request destinations captured on default and alternate hosts | [After](regression-after.log) |
| Original example after correction | Explicit CA1 argument produced the CA1 distribution URL. Omitting it selected USF. | [Updated request capture](example-after.txt) |
| Four isolated mutations | All detected, including the reminder row-indexing regression | [Mutation results](mutation-run.log) |
| Five generated help pages | Roxygen regeneration and `tools::checkRd` passed | [Generation](documentation-generation.log), [checks](documentation-check.log) |
| Full suite after mutation restoration | Passed with existing locale and dependency-version warnings | [Full suite](after-suite.log), [verified hashes](FINAL_FILE_HASHES.csv) |

The regressions use R 4.4.2, a mocked HTTP send boundary, dummy credentials and synthetic contact data. The test loads the lubridate namespace to register the numeric month method used by the existing expiration calculation. Verification covers request construction and routing.

## Reproduction

Create a temporary copy of the paths listed by `git ls-files -- DESCRIPTION NAMESPACE LICENSE R man tests inst data-raw`. Add `tests/testthat/test-Qualtrics_DistributionHost.R` to reproduce the original failures, then copy the five corrected R files for later runs. Run the full suite after the mutation driver restores the source.

```powershell
# Set $f08SourceRoot to the temporary package source copy.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f08SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f08SourceRoot '^Qualtrics_DistributionHost$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F05/generate_documentation.R $f08SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F08/run_mutations.R $f08SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F08/show_distribution_host.R (Join-Path $f08SourceRoot 'R/Qualtrics_Helper_Main.R')
```
