# Color exactly 75% completeness yellow

The user approved the SOP boundary for the Clarity and PurpleAir instant reports. When missing data is the only issue, the templates now color a cell yellow at 75% completeness or above and red below 75%. Both templates apply this rule to the recent checks and the archive completeness tables.

The yellow condition matches the entire missing-data summary and accepts up to 25% missing. Red covers the cells outside the green and yellow conditions. This handles an additional issue anywhere in the summary, including a duplicate-timestamp warning after the missing percentage. [Clarity template](../../inst/report-templates/Report_ClarityTemplate.Rmd#L58), [PurpleAir template](../../inst/report-templates/Report_PurpleAirTemplate.Rmd#L51) and [SOP evidence](DISCUSSION.md).

## Verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing full suite at `3d694e4` | Passed in a temporary copy of 245 tracked package and template paths | [Baseline](baseline-suite.log) |
| New cases against original templates | Four failures reproduced the red 75% boundary and yellow mixed issues | [Before](regression-before.log) |
| New cases after the change | Four cases passed against the actual template styles | [After](regression-after.log) |
| Synthetic 720-hour month | 540 hours present changed from red to yellow. A 539-hour record was red. Both results held for recent and archived tables for both providers. | [Original example](example-run.txt), [corrected example](example-after.txt) |
| Four isolated mutations | All detected and restored | [Mutation results](mutation-run.log) |
| Full suite after restoration | Passed with existing warnings and the source templates available | [Full suite](after-suite.log), [verified hashes](FINAL_FILE_HASHES.csv) |

The verification exercises the actual `flextable` background colors before PDF rendering. The sample uses independently calculated counts around the threshold and the report's actual recent and archived summary formatters.

## Reproduction

Create a temporary source copy of the paths from `git ls-files -- DESCRIPTION NAMESPACE LICENSE R man tests inst data-raw`. Add the new test to the original copy for the baseline regression, then copy the corrected templates for positive and mutation runs.

```powershell
# Set $f10SourceRoot to the temporary package source copy.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f10SourceRoot '^Report_CompletenessColors$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F10/show_completeness_colors.R $f10SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F10/run_mutations.R $f10SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f10SourceRoot
```
