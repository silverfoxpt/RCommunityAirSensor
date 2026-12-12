# F-12 Averaging-period labels in the analytical reports

EPA lists PM2.5 at 35 µg/m³ for a 24-hour averaging period. The regulatory form uses the annual 98th percentile of daily concentrations, averaged across three years. The project supplies the 35 line as a plot annotation in both daily plots and plots of hourly readings grouped by hour or day of week. The original label said “Hourly standard.” [EPA NAAQS table](https://www.epa.gov/criteria-air-pollutants/naaqs-table), [annotation helper](../../R/Analysis_HelperFunction.R#L266), and [PM2.5 report](../../inst/report-templates/Analysis_TemplatePM2_5.Rmd#L165).

The original NO2 template passed “Daily” text to its raw and calibrated descriptive table calls despite selecting hourly inputs and one-hour fields. The section headings already said hourly. The table helper leaves its `renameName` argument unused, so the discrepancy was in the template calls. [NO2 template](../../inst/report-templates/Analysis_TemplateNO2.Rmd#L24) and [table helper](../../R/Analysis_HelperFunction.R#L471).

## Offline reproduction

On 2026-12-11 (America/New_York), R 4.4.2 ran the original helpers from a temporary copy at `1039005`. The example built daily and hour-of-day PM2.5 ggplot objects and inspected their annotation layers. It also executed the actual two NO2 descriptive table calls on synthetic data and inspected their headers. The run exited 0 with locale and plot warnings. [Example script](show_analysis_labels.R) and [recorded output](example-run.txt).

Both plot objects attach the “Hourly standard” annotation to the line at 35. In the illustrated sample, one hour at 40 µg/m³ plus 23 hours at 10 µg/m³ yields a 24-hour average of 11.25 µg/m³. This illustrates the distinction between a point on an hourly plot and the 24-hour averaging period.

```powershell
# Set $f12Scratch to a temporary source copy containing the two paths below.
# R/Analysis_HelperFunction.R
# data-raw/Analysis_TemplateNO2.Rmd
& 'C:/Program Files/R/R-4.4.2/bin/Rscript.exe' --vanilla verification/F12/show_analysis_labels.R $f12Scratch
```

## Decision

The user approved both label corrections and keeping the 35 line across the plots. Each affected PM2.5 plot states that the 35 line is the EPA 24-hour limit shown for reference only. [Resolution](RESOLUTION.md).
