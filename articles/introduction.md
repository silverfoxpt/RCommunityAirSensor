# Introduction to the package

CoAirSensor supports community air monitoring projects that use Clarity
or PurpleAir sensors. It archives hourly and daily measurements as CSV
files for later review. Sensor health reports pair those archives with
provider status and hourly history, while the monthly analysis reports
summarize archived PM2.5 and NO2 measurements. Projects that use
Qualtrics can also collect weekly health checks from site contacts and
monthly data reviews from an analyst.

## Verify the installation

After installing CoAirSensor, open a fresh R session and run the check
below. It loads the package, shows the installed version, and reads
Clarity monitor metadata from the bundled tracking workbook. The check
runs offline using files installed with the package.

``` r

library(CoAirSensor)
packageVersion("CoAirSensor")
```

    ## [1] '1.0.0'

``` r

example_records <- system.file("extdata", package = "CoAirSensor", mustWork = TRUE)
monitors <- read_monitor_info_from_monitor_tracking("Clarity", records_folder = example_records)

stopifnot(nrow(monitors) > 0L, all(c("DeviceID", "ShortCode") %in% names(monitors)))
cat("Installation check passed.\n")
```

    ## Installation check passed.

The final message confirms that R loaded CoAirSensor and that its
workbook reader returned monitor records with the expected fields. If R
cannot find CoAirSensor,
[`.libPaths()`](https://rdrr.io/r/base/libPaths.html) shows which
libraries the current session searches. `find.package("CoAirSensor")`
gives the location when R can find the package.

Run `vignette(package = "CoAirSensor")` to list the installed guides.
For a source install, the README’s installation command uses
`build_vignettes = TRUE` to include the guides. [Repository
README](https://github.com/silverfoxpt/RCommunityAirSensor)

## Common workflows

[`setup_helper()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_helper.md)
collects project folder paths and credentials for the services you use.
The tracking workbook supplies the monitor and site information that the
download and reporting functions use. The report guide explains the
Pandoc and LaTeX requirements for the bundled PDF templates.

| Task | Functions | Result |
|----|----|----|
| Archive a month of measurements | [`save_clarity_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_clarity_to_csv.md) and [`save_purpleAir_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_purpleAir_to_csv.md) | Daily and hourly CSVs for the preceding UTC calendar month. |
| Read an archive in R | [`load_data_from_month_clarity()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_clarity.md) and [`load_data_from_month_purpleAir()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_purpleAir.md) | Daily and hourly tables organized by device or datasource ID. |
| Review sensor health and coverage | [`generate_clarity_instant_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/generate_clarity_instant_report.md) or [`generate_purple_air_instant_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/generate_purple_air_instant_report.md) | A PDF for one provider with current device status, hourly checks, and archive coverage. |
| Summarize archived measurements | [`render_monthly_analysis_reports()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/render_monthly_analysis_reports.md) | PM2.5 and NO2 PDFs from the selected month’s Clarity, Clarity reference, and PurpleAir archives. |

The Qualtrics workflows create a survey for each period from a hosted
template. After sending the survey,
[`qualtrics_retrieve_weekly_response()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_retrieve_weekly_response.md)
or
[`qualtrics_retrieve_monthly_response()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_retrieve_monthly_response.md)
saves the latest submission per recipient and the question descriptions.
The corresponding
[`qualtrics_generate_weekly_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_generate_weekly_report.md)
or
[`qualtrics_generate_monthly_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_generate_monthly_report.md)
uses those files to build a QA PDF.

## Project folders

`RECORDS_ROOT_FOLDER` holds the working copy of
`CAMNMonitorTracking.xlsx`. Its worksheets describe monitors, reference
sites, and host contacts. `UPLOAD_ROOT_FOLDER` holds the archives,
workflow logs, survey files, and reports. Some subfolders appear when
the relevant workflow first runs.

``` text
RECORDS_ROOT_FOLDER/
  CAMNMonitorTracking.xlsx

UPLOAD_ROOT_FOLDER/
  CSV/
    Clarity/
    Clarity-Reference/
    PurpleAir/
    Imports/
    Exports/
    Instant-Report/
      YYYY-MM/
    Analysis-Report/
      YYYY-MM/
    QATimeshift/
    Qualtrics/
      Monthly/
        Reports/
      Weekly/
        Reports/
```

The provider folders organize archive CSVs by month. Instant reports use
the reference date’s month in their output path. Analysis reports use
the month of the archived measurements. For example, a June 2026 instant
report can review May measurements, and the analysis PDFs for that month
go under `CSV/Analysis-Report/2026-05/`.

`CSV/Imports/` holds the survey roster, question mappings, and
unresolved monitor tracker. The workflows write progress logs to
`CSV/Exports/` and keep monthly snapshots of the tracking workbook in
`CSV/QATimeshift/`. The weekly and monthly Qualtrics folders hold
response and question-description CSVs, with a `Reports/` subfolder for
the PDFs.

## Workflow guides

- [`vignette("setting-up", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/setting-up.md)
  explains the project configuration, tracking workbook, and survey
  roster.
- [`vignette("download-monthly-data", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/download-monthly-data.md)
  covers archive downloads, completion logs, and retries.
- [`vignette("sensor-reports", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/sensor-reports.md)
  explains PDF setup, report dates, and how to interpret the results.
- [`vignette("monthly-qa-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/monthly-qa-surveys.md)
  and
  [`vignette("weekly-community-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/weekly-community-surveys.md)
  follow their respective surveys from template update through
  reporting.
