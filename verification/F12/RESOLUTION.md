# Identify the EPA 24-hour PM2.5 reference

The user approved correcting the averaging-period labels and keeping the 35 µg/m³ PM2.5 line on all affected plots. Daily device, daily site, hour-of-day and day-of-week plots label the line “EPA 24-hour reference” and explain in the caption that the 24-hour limit is shown for reference only. The raw and calibrated NO2 descriptive table calls now use hourly labels for the one-hour fields. [EPA NAAQS table](https://www.epa.gov/criteria-air-pollutants/naaqs-table), [discussion](DISCUSSION.md) and [NO2 template](../../inst/report-templates/Analysis_TemplateNO2.Rmd#L24).

## Verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `1039005` | Passed in a temporary copy of 246 tracked package and template paths | [Baseline](baseline-suite.log) |
| New cases against the original source | Exposed stale plot and template labels and the missing reference note | [Before](regression-before.log) |
| New cases after the change | Five cases and 23 assertions passed across all four plot types and the NO2 template | [After](regression-after.log) |
| Rendered 3.25-inch hourly PM2.5 plot | PDF text contained the 35 µg/m³ annotation and reference-only caption | [PDF check](pdf-check.txt) |
| Five temporary mutations | All detected and restored | [Mutation results](mutation-run.log) |
| Generated annotation help | Roxygen generation and `tools::checkRd` passed | [Generation](documentation-generation.log), [check](documentation-check.log) |
| Full suite after restoring the corrected files | Passed with recorded locale, dependency-version, and plot-deprecation warnings | [Full suite](after-suite.log), [verified hashes](FINAL_FILE_HASHES.csv) |

Tests inspect ggplot layers and captions using synthetic data. A single hourly plot was rendered to check the annotation, including the microgram symbol, and caption at half-page width. The NO2 check inspects the actual table arguments in the source template. [Original example](example-run.txt) and [corrected example](example-after.txt).

## Reproduction

Create a temporary copy of the paths from `git ls-files -- DESCRIPTION NAMESPACE LICENSE R man tests inst data-raw`. Add the regression file to see the original failures, then copy the corrected helper and template for the positive runs.

```powershell
# Set $f12SourceRoot to the temporary package source copy.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f12SourceRoot '^Analysis_AveragingLabels$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F12/show_analysis_labels.R $f12SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F12/run_mutations.R $f12SourceRoot
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f12SourceRoot
```
