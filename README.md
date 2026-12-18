
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CoAirSensor

CoAirSensor downloads and archives Clarity and PurpleAir sensor data and
generates air quality reports. It also supports Qualtrics workflows for
monitoring and quality assurance.

## Installation

Install [R 4.4.2 or later](https://cran.r-project.org/) and download or
clone the CoAirSensor source. Open R in the repository root and run the
following once to install CoAirSensor and its required packages in your
usual R library.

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
previous complete month, and generates instant reports. With both
providers configured, it also generates the combined monthly analysis
reports. It writes the downloads and reports under `UPLOAD_ROOT_FOLDER`.

### PDF report tools

Install [Pandoc 2.8 or later](https://pandoc.org/installing.html) and
make it available on `PATH`. RStudio can supply Pandoc in its console.
[Pandoc discovery in R
Markdown](https://rmarkdown.rstudio.com/docs/reference/find_pandoc.html)

The bundled PDF templates also require LaTeX. Run
`tinytex::install_tinytex()` once after installing CoAirSensor and then
restart R, or use an existing LaTeX installation with `pdflatex` on
`PATH`. [TinyTeX
setup](https://pkg.yihui.org/rmarkdown-cookbook/install-latex)

## Monthly analysis reports

During `setup_helper()`, you can create
`UPLOAD_ROOT_FOLDER/CSV/Analysis-Report` in advance. The report workflow
creates the base directory and month subfolder as needed. The report
timezone defaults to fixed UTC−05:00.

``` r
reports <- CoAirSensor::render_monthly_analysis_reports(as.Date("2026-04-01"))
```

With the bundled templates, April’s reports are
`Analysis_TemplatePM2_5.pdf` and `Analysis_TemplateNO2.pdf` in
`UPLOAD_ROOT_FOLDER/CSV/Analysis-Report/2026-04/`. The returned
`pm25_output` and `no2_output` give their full paths. Custom templates
use the same monthly destination and their configured output formats.

## Sandbox for developers and reviewers

Run [liveTest.R](packageHelperCode/liveTest.R) from the repository root
to verify a fresh installation in a temporary R library.

``` sh
Rscript --vanilla packageHelperCode/liveTest.R
```

On Windows, you can use the full path to `Rscript.exe` in your R
installation’s `bin` directory. Without `.RTestEnviron`, the script
verifies that CoAirSensor installs and loads. Create `.RTestEnviron`
with `CoAirSensor::setup_helper(testing = TRUE)` in interactive R. Keep
the file local because it contains API keys.

With `.RTestEnviron` present, the script makes live calls. The download
and PDF steps use both sensor API keys, the configured folders and the
monitor workbook. The script checks for Pandoc 2.8 or later, and the
PDFs also require LaTeX.

Run the monthly Qualtrics commands in two stages for a new survey.
Configure the test Qualtrics account and roster, then run the update,
create and send commands. After the analyst submits a response, run
retrieval and PDF generation. The final `send_email = TRUE` call sends
the QA report using the configured SMTP2GO settings and recipients.
