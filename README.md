
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CoAirSensor

<!-- badges: start -->

[![R package checks on
main](https://github.com/silverfoxpt/RCommunityAirSensor/actions/workflows/R-CMD-check.yaml/badge.svg?branch=main)](https://github.com/silverfoxpt/RCommunityAirSensor/actions/workflows/R-CMD-check.yaml)
[![Main R line coverage snapshot,
85.7%](https://img.shields.io/badge/Main_R_coverage_snapshot-85.7%25-2C7A65)](agent_info/verification/README.md#ver-gen-312)
[![Download source
ZIP](https://img.shields.io/badge/Download-source_ZIP-2C7A65?logo=github)](https://github.com/silverfoxpt/RCommunityAirSensor/archive/refs/heads/main.zip)
[![Requires R 4.4.2 or
newer](https://img.shields.io/badge/R-4.4.2%2B-276DC3?logo=r)](https://cran.r-project.org/)
[![MIT
license](https://img.shields.io/badge/License-MIT-2C7A65)](LICENSE)

<!-- badges: end -->

CoAirSensor downloads and archives Clarity and PurpleAir sensor data and
generates air quality reports. It also supports Qualtrics workflows for
monitoring and quality assurance.

## Installation

Install R 4.4.2 or later and download or clone the CoAirSensor source.
The `mailR` dependency requires Java through `rJava`. Set `JAVA_HOME` to
your Java installation if R cannot locate it. Open R in the repository
root and run the following once to install CoAirSensor in your usual R
library. [Download R](https://cran.r-project.org/)

``` r
install.packages("remotes", repos = "https://cloud.r-project.org")
remotes::install_local(".", build = FALSE, upgrade = "never",
                       repos = "https://cloud.r-project.org")
```

## User demo

Run `CoAirSensor::setup_helper()` in your regular R session. Enter the
API key for each provider you use and set the upload and records
folders. Populate `CAMNMonitorTracking.xlsx` in the records folder with
your monitor information. Restart R so it loads the settings from your
`.Renviron`.

After installing the report tools below, run the [user
demo](packageHelperCode/userDemo.R) from the repository root in your
regular R session.

``` r
source("packageHelperCode/userDemo.R")
```

The demo makes live requests for each configured provider, downloads the
previous UTC calendar month, and generates instant reports. With both
providers configured, it also generates the combined monthly analysis
reports. It writes the downloads and reports under `UPLOAD_ROOT_FOLDER`.
See the download guide for the automation modes that control incomplete
archives. [Monthly download
automation](human_doc/Monthly_Download_Automation.md)

Instant reports use saved archives and query live provider status, even
when you select an earlier month. By default they write to
`UPLOAD_ROOT_FOLDER/CSV/Instant-Report/YYYY-MM/`, where `YYYY-MM` is the
month of the report’s reference date.

### PDF report tools

Install Pandoc 2.8 or later and make it available on `PATH`. RStudio can
supply Pandoc in its console. [Pandoc
installation](https://pandoc.org/installing.html) · [Pandoc discovery in
R
Markdown](https://rmarkdown.rstudio.com/docs/reference/find_pandoc.html)

The bundled PDF templates also require LaTeX. Run
`tinytex::install_tinytex()` once after installing CoAirSensor and then
restart R, or use an existing LaTeX installation with `pdflatex` on
`PATH`. [TinyTeX
setup](https://pkg.yihui.org/rmarkdown-cookbook/install-latex)

## Monthly analysis reports

Select a month with Clarity and PurpleAir archives under
`UPLOAD_ROOT_FOLDER`. The workflow also reads the Clarity reference
archive folder and the tracking workbook. It creates
`CSV/Analysis-Report` and the month subfolder as needed.

``` r
reports <- CoAirSensor::render_monthly_analysis_reports(as.Date("2026-04-01"))
```

The example writes `Analysis_TemplatePM2_5.pdf` and
`Analysis_TemplateNO2.pdf` to
`UPLOAD_ROOT_FOLDER/CSV/Analysis-Report/2026-04/`. The returned
`pm25_output` and `no2_output` give their full paths. Instant and
analysis reports default to fixed UTC-05:00. Pass
`timezone = "America/New_York"` for Eastern time with daylight saving.
To customize a report, place an R Markdown file with the bundled
filename in `REPORT_TEMPLATE_FOLDER`. [Bundled report
templates](inst/report-templates/)

## Offline test suite

From the repository root, run the following in R after installing the
package dependencies. The suite uses local fixtures and mocked services.
Install the PDF tools above to include the Qualtrics PDF cases.

``` r
install.packages(c("testthat", "pkgload", "httptest2", "mockery"))
testthat::test_local(".")
```

See the project test catalog for a fresh-session runner and the
verification record for the latest results. [Test
catalog](agent_info/testing/README.md#test-gen-903) · [Verification
record](agent_info/verification/README.md#ver-gen-305)

## Sandbox for developers and reviewers

Run the sandbox script from the repository root to verify a fresh
installation in a temporary R library. [Sandbox
script](packageHelperCode/liveTest.R)

``` sh
Rscript --vanilla packageHelperCode/liveTest.R
```

On Windows, use the full path to `Rscript.exe` in your R installation’s
`bin` directory if it is outside `PATH`. The script installs and loads
CoAirSensor in a temporary library. The presence of `.RTestEnviron`
enables live downloads, report rendering, Qualtrics updates and
invitations, and SMTP2GO email in the same run. Create that local
credentials file with `CoAirSensor::setup_helper(testing = TRUE)` in
interactive R.

The live download and PDF stages use both sensor API keys, the
configured folders, the monitor workbook, and the PDF tools above.

For a new monthly survey, run the Qualtrics stages separately in an
interactive R session. Load the test configuration and set one `Analyst`
in `CSV/Imports/MainPersonnel.csv`, then update, create, and send the
survey.

``` r
readRenviron(".RTestEnviron")
CoAirSensor::qualtrics_update_monthly_template_survey()
CoAirSensor::qualtrics_create_monthly_survey()
CoAirSensor::qualtrics_send_monthly_survey()
```

After the analyst submits a response, retrieve it and render the QA
report. Set `send_email = TRUE` on the report call to send the PDF
through SMTP2GO to the Maintainer and Admin contacts. [Monthly Qualtrics
template guide](human_doc/Qualtrics_Monthly_Template_Naming.md)

``` r
CoAirSensor::qualtrics_retrieve_monthly_response()
CoAirSensor::qualtrics_generate_monthly_report()
```
