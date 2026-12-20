# Development Sandbox

The CoAirSensor repository includes a runner for checking installation
from source and exercising the package against test accounts. The
installation runner uses a temporary R library. The offline suite
exercises package behavior with fixtures and mocked services. A live run
uses the project folders and accounts configured for the sandbox.

## Verify a disposable installation

Run the following from the repository root in a checkout without a
`.RTestEnviron` file. The script starts from a source checkout, fetches
the dependencies into a temporary library, installs CoAirSensor, and
loads its namespace. The dependency installation requires access to the
package repository.

``` sh
Rscript --vanilla packageHelperCode/liveTest.R
```

In this mode the runner prints `CoAirSensor is ready` and completes
without loading project credentials. [Sandbox
runner](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/packageHelperCode/liveTest.R)

## Run the offline suite

The test suite uses local fixtures and mocked API responses to check the
download, reporting, and survey workflows. From a disposable source
copy, start a fresh R session with the test dependencies installed and
the service credentials and project paths unset. The test catalog
includes a runner that clears those settings and can select tests by
filename. [Offline test
runner](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/agent_info/testing/README.md#test-gen-903)

``` r

testthat::test_local(".", reporter = "summary", stop_on_failure = TRUE)
```

The PDF cases use Pandoc and a local LaTeX installation. In the session
used for checks, `rmarkdown::pandoc_available("2.8")` tests for the
sandbox runner’s minimum Pandoc version and `Sys.which("pdflatex")`
shows the available LaTeX engine. The report guide covers the tools
needed by the bundled templates. See
[`vignette("sensor-reports", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/sensor-reports.md).

## Build the documentation site

Pkgdown 2.2.1 passes the original math rendering flags to Pandoc. Use
Pandoc 3.10 for this build. Pandoc 3.11 introduced the replacement
`--math-method` option and began warning about the original flags.
[Pandoc 3.11 release
notes](https://github.com/jgm/pandoc/releases/tag/3.11)

Install the site tools and the compatible Pandoc version once. The build
uses Pandoc 3.10 for the duration of the command.

``` r

install.packages(c("pandoc", "pkgdown"))
pandoc::pandoc_install("3.10")
```

``` r

pandoc::with_pandoc_version(
  "3.10",
  pkgdown::build_site(new_process = FALSE),
  rmarkdown = TRUE
)
```

## Configure a live sandbox

The same runner attempts the live stages when `.RTestEnviron` is present
in the checkout. It uses credentials for both sensor providers, writes
archives and reports to the configured folders, updates a hosted monthly
Qualtrics template, creates and distributes a survey, and attempts to
retrieve a response and send a report. The temporary R library isolates
the installation. The configured paths, hosted projects, and recipients
determine where the live operations take effect.

With CoAirSensor installed in a development library, open interactive R
from the repository root and run
`CoAirSensor::setup_helper(testing = TRUE)` to create the test
configuration. Choose sandbox credentials, separate upload and records
folders, and a copy of the hosted Qualtrics template. Populate the
workbook and use only intended test recipients in
`CSV/Imports/MainPersonnel.csv`. The full runner checks both provider
keys, the folder structure, the workbook, and Pandoc before its download
stages. Project configuration is described in
[`vignette("setting-up", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/setting-up.md).

## Run the monthly survey in phases

The invitation and the analyst submission happen at different times. The
combined runner proceeds straight from sending to retrieval, so a fresh
monthly survey is best exercised in phases. In the installed development
session, load the sandbox settings, update the template, and send the
survey to the test analyst.

``` r

stopifnot(readRenviron(".RTestEnviron"))
survey_date <- Sys.Date()

CoAirSensor::qualtrics_update_monthly_template_survey()
CoAirSensor::qualtrics_create_monthly_survey(current_date = survey_date)
CoAirSensor::qualtrics_send_monthly_survey(current_date = survey_date)
```

After the analyst submits a test response, retrieve it and render the
local PDF. Keep the date within the survey month used for creation and
distribution. If you have restarted R, load the test configuration again
and set `survey_date` to the date recorded when you sent the invitation.

``` r

CoAirSensor::qualtrics_retrieve_monthly_response(current_date = survey_date)
CoAirSensor::qualtrics_generate_monthly_report(
  current_date = survey_date, send_email = FALSE
)
```

The local PDF is available under `CSV/Qualtrics/Monthly/Reports/` in the
sandbox upload folder. After reviewing it, call the report function with
`send_email = TRUE` to render and email the PDF to the sandbox
`Maintainer` and `Admin` recipients through SMTP2GO. See
[`vignette("monthly-qa-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/monthly-qa-surveys.md)
for report inputs and delivery behavior.
