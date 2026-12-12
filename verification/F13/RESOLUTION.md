# F-13 Analytical plot corrections

## Disclose readings above the 500 cutoff

The user approved retaining the cutoff and showing each reading above it beneath the corresponding analytical plot. The warning gives a count on the plot. The report prints the full list immediately below the figure with each supplied timestamp, value, device, and series label where applicable. The two-column renderer labels each list with its plot title. Report text can continue onto subsequent pages. [Discussion](DISCUSSION.md), [PM2.5 template](../../inst/report-templates/Analysis_TemplatePM2_5.Rmd), and [NO2 template](../../inst/report-templates/Analysis_TemplateNO2.Rmd).

A synthetic report with every reading above 500 exposed an empty color-scale error before the graph could print. The summary now shows a count of zero and missing statistics for such a series. The two-column figure uses `patchwork::wrap_plots()` to compose the plots in a fresh process. Plot range and time grouping are separate F-13 decisions.

### Table cutoff verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `d737d26` | Passed with recorded warnings | [Baseline](baseline-suite.log) |
| Regression cases on the original source | Exposed the missing captions and warning lists | [Before](regression-before.log) |
| Targeted regression cases | Six passed across the table, figure builders and both source templates | [After](regression-after.log) |
| Three isolated mutations | All detected, with the workspace and restored helper hashes matching | [Mutation log](mutation-run.log) |
| Generated help | Roxygen generation and all three `tools::checkRd()` checks passed | [Generation](documentation-generation.log), [check](documentation-check.log) |
| Full suite after restoration | Passed with recorded warnings | [Full suite](after-suite.log) |
| Full synthetic PM2.5 and NO2 PDFs | Both rendered. The knitted sources contained all 130 and 322 expected list entries respectively, including the last timestamp. | [Render log](pdf-render.log) |

Checks ran with R 4.4.2 and synthetic readings from an isolated copy. The original table-cutoff implementation, tests, and reproduction scripts are available at `147e8dc`.

## Limit the plot display to 60

The user approved an upper display bound of 60 and including readings above it in the boxplot medians. The analytical report plots calculate statistics on their observations before the 0–60 display window is applied. This also gives the hourly and weekly mean lines the same input as the boxes. The captions count readings strictly above 60 and the figure notes list their timestamps and values. A reading above 500 appears once in the existing 500 list.

The original example of 10, 20, 30, and 90 µg/m³ now shows a median of 25, a mean of 37.5, a display range of 0–60, and a timestamped entry for 90. [Original example](plot-limits-example.txt) and [corrected example](plot-limits-after.txt).

### Plot range verification

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `147e8dc` | Passed with recorded warnings | [Baseline](plot-range-baseline.log) |
| New regressions against the original source | Detected pre-statistic censoring and the missing warning contents | [Before](plot-range-before.log) |
| Nine targeted cases | Passed, including the 60 and 500 boundaries, plotted statistics and both templates | [After](plot-range-after.log) |
| Four isolated mutations | Detected and restored | [Mutation results](plot-range-mutations.log) |
| Both synthetic reports knitted | The PM2.5 and NO2 report sources contain all 134 and 325 expected entries respectively | [Knitted output check](plot-range-knit.log) |
| Both synthetic PDFs | Rendered from the two report templates | [PDF run](plot-range-pdf.log) |
| Generated help | Roxygen generation and `tools::checkRd()` passed | [Generation](plot-range-documentation.log) and [check](plot-range-check-rd.log) |
| Full test suite after restoration | Passed with recorded warnings | [Full suite](plot-range-suite.log) |

```powershell
# Set $f13Source to a temporary package source copy containing the updated files.
# Set $f13Pandoc to the directory containing pandoc.exe.
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F01/run_tests.R $f13Source '^Analysis_TableCutoff$'
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F13/run_mutations.R $f13Source --plot-range
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F13/check_report_output.R $f13Source $f13Pandoc
```

## Choose the report timezone

`render_monthly_analysis_reports()`, `generate_clarity_instant_report()`, and `generate_purple_air_instant_report()` accept `timezone`. The default is `"Etc/GMT+5"`, fixed UTC−05, with `"UTC-5"` accepted as an alias. A zone such as `"America/New_York"` uses its daylight-saving rules. Dates supplied as `Date` are calendar dates. POSIX timestamps keep their instants and acquire a date in the selected report timezone.

The graphs convert instants before assigning dates, hours or weekdays. Instant-report status times, archived samples and analytical cutoff warnings show the converted timestamps with their offsets. Recent-data windows use local calendar boundaries and send UTC instants to both providers. The QA counts use the hourly UTC samples within that window. Archived completeness uses the UTC month of the downloaded files. To receive `timezone`, an older custom template can declare the parameter in its YAML. [Clarity report request](https://api-docs.clarity.io/v2/measurements/report-request.html) and [PurpleAir history requests](https://community.purpleair.com/t/loop-api-calls-for-historical-data/4623).

| Check | Result | Evidence |
| --- | --- | --- |
| Pre-timezone full suite | Passed on the source copy that included the previous F-13 plot changes | [Baseline](timezone-baseline.log) |
| New cases against the pre-timezone implementation | Exposed the missing timezone override | [Before](timezone-before.log) |
| Seven timezone cases | Passed for UTC−05 defaults, date and hour grouping, DST boundaries, both analysis outputs and both instant entry points | [Targeted suite](timezone-regression.log) |
| Both analysis templates knitted | Report sources contain the expected cutoff entries in Eastern daylight time | [Analysis renders](timezone-analysis-knit.log) |
| Three temporary mutations | Detected and restored in the isolated copy | [Mutation results](timezone-mutations.log) |
| Eleven regenerated help topics | Passed `checkRd()` with the package's UTF-8 encoding | [Help check](timezone-check-rd.log) |
| Full suite after restoration | Passed with recorded warnings | [Full suite](timezone-suite.log) |

```r
render_monthly_analysis_reports(as.Date("2026-07-01"), timezone = "America/New_York")
generate_clarity_instant_report(timezone = "America/New_York")
generate_purple_air_instant_report(timezone = "America/New_York")
```

## Report reference monitors as calibrated

The user confirmed that the PM2.5 and NO2 reports should use reference monitors for calibrated comparison measurements only. Both reports now explain the policy at the top of Descriptive Statistics. Paired boxplots and individual daily trends omit the reference raw series and its out-of-range warnings. A reference input may lack a raw field or contain a value in that field. A report with only reference measurements can generate an empty raw table.

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `639761c` | Passed with recorded warnings | [Baseline](reference-baseline.log) |
| New cases against the original source | Detected errors from missing raw fields and the empty raw table | [Before](reference-before.log) |
| Four targeted cases | Passed for reference fields, calibrated legends, both templates and the empty table | [Targeted suite](reference-regression.log) |
| Both complete analysis templates knitted | The note was present, the seeded raw reference values were absent from both warning lists, and all expected genuine entries were present | [Report check](reference-knit.log) |
| Three temporary mutations | Detected and restored | [Mutation results](reference-mutations.log) |
| Regenerated plot help | Both topics passed `checkRd()` | [Help check](reference-check-rd.log) |
| Full suite after restoration | Passed with recorded warnings | [Full suite](reference-suite.log) |
