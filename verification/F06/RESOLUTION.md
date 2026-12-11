# Recognize the Clarity humidity field in spike screening

Verified 2026-12-11 (America/New_York) against baseline `14153816daedbca2f228c15d69652997ccec3035`. The user approved recognizing the report's `relHumidInternal1HourMean.raw` column as humidity. The classifier now matches that exact field name case-insensitively, alongside its existing `humidity` match. It applies the documented default of 101% relative humidity or the supplied `humidity_threshold`, and flags values strictly above that threshold. [Discussion and evidence](DISCUSSION.md).

## Verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing full test suite | Passed before the change | [Baseline log](baseline-suite.log) |
| New humidity regressions against original code | Two assertion failures reproduced the default and override errors | [Before log](regression-before.log) |
| New humidity regressions after the fix | Three cases and four assertions passed | [After log](regression-after.log) |
| Synthetic run of helper and report summary | Default outlier count fell from four to two. With an explicit 102% cutoff, no sample readings qualified. | [Before example](example-run.txt), [after example](example-after.log) |
| Two isolated mutations | Tests detected an inclusive cutoff and a hard-coded humidity threshold | [Mutation log](mutation-run.log), [inclusive cutoff](M-F06-001.log), [ignored override](M-F06-002.log) |
| Full suite after mutation restoration | Passed on R 4.4.2 with existing locale and dependency-version warnings | [Full suite](after-suite.log), [SHA-256 hashes](FINAL_FILE_HASHES.csv) |

The regressions use synthetic values and expectations derived directly from the approved threshold. The summary example executed the report's summary function in isolation. Full report rendering and live services were outside the verification scope.

## Reproduce

Create a temporary source copy using the tracked paths from `git ls-files -- DESCRIPTION NAMESPACE LICENSE R man tests inst data-raw` (241 at baseline). Run the full suite there for the baseline. Copy the new test into the isolated tree to reproduce the original failures. Copy the corrected helper for the positive and mutation runs, then run the full suite again after restoration.

```powershell
# Set $f06SourceRoot to the temporary package source copy before running.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f06SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f06SourceRoot '^Clarity_Humidity$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F06/run_mutations.R $f06SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F06/show_humidity_spikes.R (Join-Path $f06SourceRoot 'R')
```
