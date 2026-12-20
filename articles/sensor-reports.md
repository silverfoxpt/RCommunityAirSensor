# Generating and interpreting analysis and instant reports

The tracking workbook and a month of archived measurements supply data
for two kinds of reports. An instant report checks the health and data
coverage of one provider’s monitors. The monthly analysis reports
summarize particulate matter (PM2.5) and nitrogen dioxide (NO2) across
the network.
[`vignette("download-monthly-data", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/download-monthly-data.md)
covers the workbook and archive setup for both.

## Prepare to render PDFs

The bundled templates use Pandoc to prepare the report and LaTeX to
produce the PDF. In the R session that will render the reports, check
for the demo’s minimum Pandoc version with
`rmarkdown::pandoc_available("2.8")` and for the LaTeX engine with
`Sys.which("pdflatex")`. TinyTeX is one way to install LaTeX. [Pandoc
installation](https://pandoc.org/installing.html) · [LaTeX setup for R
Markdown](https://pkg.yihui.org/rmarkdown-cookbook/install-latex)

## Instant reports

An instant report checks the archive and hourly history for the calendar
month before `current_date`. The status section makes a fresh request to
the provider even when the measurements come from a historical month.
For PurpleAir, the online check compares the live last-seen time with
the supplied reference date or timestamp, so a last-seen time after that
date can still yield an online status.

The following calls review November 2026 and use the December reference
date to name the PDF and its folder, `CSV/Instant-Report/2026-12/`. Run
the call for your provider after saving the November archives and
setting up credentials.

``` r

library(CoAirSensor)

reference_date <- as.Date("2026-12-16")
generate_clarity_instant_report(current_date = reference_date, timezone = "America/New_York")
generate_purple_air_instant_report(current_date = reference_date, timezone = "America/New_York")
```

The report timezone sets the hourly history window and plot labels,
while the archive checks use the UTC calendar month of the saved
downloads. The default report offset is fixed at UTC−05:00. The example
uses `"America/New_York"` so the report follows Eastern daylight saving
rules.

### Interpret the checks

The hourly checks flag spikes, prolonged sequences, dominant trends, and
timestamp gaps or duplicates. The PM2.5 spike rule flags hourly values
above 100 µg/m³. Where the prolonged sequence rule applies, the default
flags runs that exceed 12 elapsed hours. A trend flag appears when
changes in one direction account for at least 95% of all rows. The first
row and comparisons involving missing values count only toward the
denominator. Site activity, maintenance records, and nearby measurements
help explain why a sensor triggered a flag.

The archive tables show which required columns are present in the daily
and hourly files and how much hourly data each field contains. Coverage
counts each expected UTC timestamp on the hour once within the archive
month if it has a nonmissing measurement, including zero. Green marks
full coverage. Yellow marks a field with missing hours and at least 75%
coverage, and red marks lower coverage or an absent field.

In the Clarity report excerpt below, every expected timestamp is
present, and the NO2 value field is missing for 1.39% of hours in one
row. The report shows coverage by measurement field even when the
timestamp column is complete. The excerpt omits the device and site
columns.

![Clarity archive coverage table with complete timestamps and 1.39%
missing NO2 value hours in one
row.](figures/report-instant-coverage.png)

Clarity archive coverage table with complete timestamps and 1.39%
missing NO2 value hours in one row.

The checks associate files with devices and frequencies, inspect
required headers, and measure hourly coverage. During review, compare
the full archive filenames with the workbook and the expected period and
frequency. See
[`vignette("data-quality-and-traceability", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/data-quality-and-traceability.md)
for how these checks fit together.

## Analysis reports

The analysis renderer reads the daily and hourly files in the Clarity
monitor, Clarity reference, and PurpleAir archive folders. It joins the
measurements from the selected month with the tracking workbook so they
can be compared across sites. Pass a date in the measurement month to
[`render_monthly_analysis_reports()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/render_monthly_analysis_reports.md).

``` r

library(CoAirSensor)

reports <- render_monthly_analysis_reports(as.Date("2026-11-01"))
c(PM2.5 = reports$pm25_output, NO2 = reports$no2_output)
```

The bundled templates write `Analysis_TemplatePM2_5.pdf` and
`Analysis_TemplateNO2.pdf` under `CSV/Analysis-Report/2026-11/` in the
upload folder. Along with the output paths, the renderer returns the
assembled data. If you need to inspect the input for a particular device
first,
[`load_data_from_month_clarity()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_clarity.md)
and
[`load_data_from_month_purpleAir()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_purpleAir.md)
return the archive tables by device ID.

The reports summarize measurements over time and across site groups. The
PM2.5 report shows PurpleAir’s `pm2.5_atm` and `pm2.5_alt` estimates
alongside Clarity’s raw and value fields. Interpret the series in light
of their provider fields and averaging periods. [PurpleAir PM2.5
variants](https://community.purpleair.com/t/what-is-the-difference-between-cf-1-atm-and-alt/6442)

The two panels compare daily PM2.5 concentrations from monitors and
reference instruments at two sites. The excerpt retains the November
concentrations and uses generic site and monitor labels. The plotted EPA
levels give a visual reference for the measurements. The 24-hour
standard uses the 98th percentile of daily concentrations averaged over
three years, and the annual standard has its own multi-year form. [EPA
standards
table](https://www.epa.gov/criteria-air-pollutants/naaqs-table)

![Two panels of daily monitor and reference PM2.5 measurements in
November, with generic site and monitor
labels.](figures/report-analysis-pm25.png)

Two panels of daily monitor and reference PM2.5 measurements in
November, with generic site and monitor labels.

## Use a project-specific template

The renderer looks in `REPORT_TEMPLATE_FOLDER` for a file with the
bundled template’s name and uses the bundled version if it finds no
match. Name a Clarity instant report override
`Report_ClarityTemplate.Rmd`, or pass the template path directly for an
individual report.

## Inner workings

### Instant report

The report combines three kinds of evidence. Current status describes
what the provider reports at run time, the preceding month’s hourly
history supplies the anomaly checks, and the saved UTC archive supplies
the file and coverage checks.

![An instant report reads the tracking workbook and archive, requests
live status and hourly history, and renders the provider-specific checks
to PDF.](figures/workflow-instant-report.svg)

An instant report reads the tracking workbook and archive, requests live
status and hourly history, and renders the provider-specific checks to
PDF.

### Monthly analysis reports

The analysis uses the local archives for the measurement month. The
workbook links device and reference identifiers to sites, which the
templates use when organizing the pollutant summaries and plots.

![The monthly analysis matches daily and hourly archive series to the
workbook before rendering the PM2.5 and NO2
PDFs.](figures/workflow-analysis-report.svg)

The monthly analysis matches daily and hourly archive series to the
workbook before rendering the PM2.5 and NO2 PDFs.
