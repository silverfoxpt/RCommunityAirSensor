
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CoAirSensor

CoAirSensor archives Clarity and PurpleAir measurements for community
air monitoring networks. The package saves hourly and daily measurements
as CSV files that feed sensor health checks and monthly air quality
reports. Its Qualtrics workflows collect weekly health checks from site
contacts and monthly data reviews from an analyst.

## Install from source

Install R 4.4.2 or later and make Pandoc available to R so the
installation can build the user guides. Clone or download the source
repository, then run the following from its root directory. [Source
repository](https://github.com/silverfoxpt/RCommunityAirSensor) ·
[Download R](https://cran.r-project.org/) · [Install
Pandoc](https://pandoc.org/installing.html)

``` r
install.packages("remotes", repos = "https://cloud.r-project.org")
remotes::install_local(
  ".", build_vignettes = TRUE, upgrade = "never",
  repos = "https://cloud.r-project.org"
)
```

## Preview an archive month

Both download functions use the UTC calendar month before the reference
date. A reference date of June 1 selects May, and
`previous_month_bounds()` shows the date range without contacting either
provider.

``` r
bounds <- CoAirSensor::previous_month_bounds(as.Date("2026-06-01"), date_only = TRUE)
writeLines(paste(bounds$start, "through", bounds$end))
```

    ## 2026-05-01 through 2026-05-31

After configuring the project folders and provider credentials with
`setup_helper()`, pass the same June date to `save_clarity_to_csv()` or
`save_purpleAir_to_csv()` to download the May archive.

## User guides

Open these guides from R after installation.

| Guide | What it covers |
|----|----|
| `vignette("download-monthly-data", package = "CoAirSensor")` | Set up the tracking workbook, download a month, and handle incomplete requests. |
| `vignette("sensor-reports", package = "CoAirSensor")` | Generate sensor health and monthly analysis reports and interpret their results. |
| `vignette("qualtrics-workflows", package = "CoAirSensor")` | Update surveys, send invitations, retrieve responses, and produce QA reports. |

Function arguments and defaults are available in R help, for example
with `?CoAirSensor::setup_helper`. The source repository includes a demo
that downloads data and renders reports. [Sensor workflow
demo](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/packageHelperCode/userDemo.R)

## Offline test suite

From the repository root, run `testthat::test_local(".")` after
installing the package and test dependencies. The suite uses local
fixtures and mocked services. The report guide lists the tools required
by PDF tests. [Test
catalog](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/agent_info/testing/README.md#test-gen-903)

## Sandbox for developers and reviewers

`Rscript --vanilla packageHelperCode/liveTest.R` installs CoAirSensor in
a temporary R library. If `.RTestEnviron` is present, the script can
make live downloads, render PDFs, update hosted surveys, and send
invitations or email. Create that file with
`CoAirSensor::setup_helper(testing = TRUE)` and use sandbox credentials
and recipients for a live run. [Sandbox
script](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/packageHelperCode/liveTest.R)

CoAirSensor is distributed under the [MIT license](LICENSE.md).
