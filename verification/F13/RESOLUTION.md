# Disclose readings above the 500 cutoff

The user approved retaining the cutoff and showing each reading above it beneath the corresponding analytical plot. The warning gives a count on the plot. The report prints the full list immediately below the figure with each supplied timestamp, value, device, and series label where applicable. The two-column renderer labels each list with its plot title. Report text can continue onto subsequent pages. [Discussion](DISCUSSION.md), [PM2.5 template](../../data-raw/Analysis_TemplatePM2_5.Rmd), and [NO2 template](../../data-raw/Analysis_TemplateNO2.Rmd).

A synthetic report with every reading above 500 exposed an empty color-scale error before the graph could print. The summary now shows a count of zero and missing statistics for such a series. The two-column figure uses `patchwork::wrap_plots()` to compose the plots in a fresh process. Plot range and time grouping are separate F-13 decisions.

## Verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `d737d26` | Passed with recorded warnings | [Baseline](baseline-suite.log) |
| Regression cases on the original source | Exposed the missing captions and warning lists | [Before](regression-before.log) |
| Targeted regression cases | Six passed across the table, figure builders and both source templates | [After](regression-after.log) |
| Three isolated mutations | All detected, with the workspace and restored helper hashes matching | [Mutation log](mutation-run.log) |
| Generated help | Roxygen generation and all three `tools::checkRd()` checks passed | [Generation](documentation-generation.log), [check](documentation-check.log) |
| Full suite after restoration | Passed with recorded warnings | [Full suite](after-suite.log) |
| Full synthetic PM2.5 and NO2 PDFs | Both rendered. The knitted sources contained all 130 and 322 expected list entries respectively, including the last timestamp. | [Render log](pdf-render.log) |

Checks ran with R 4.4.2 and synthetic readings in isolated source copies. The plots retain the existing F-12 reference caption. The 0–60 plot range was demonstrated separately for the next discussion. [Plot-range example](plot-limits-example.txt).

```powershell
# Set $f13Source to a temporary package source copy containing the updated files.
# Set $f13Pandoc to the directory containing pandoc.exe.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f13Source '^Analysis_TableCutoff$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F13/run_mutations.R $f13Source
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F13/check_report_output.R $f13Source $f13Pandoc
```
