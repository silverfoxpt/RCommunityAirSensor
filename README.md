
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CoAirSensor

CoAirSensor archives Clarity and PurpleAir measurements for community
air monitoring networks. The package saves hourly and daily measurements
as CSV files that feed sensor health checks and monthly air quality
reports. Its Qualtrics workflows collect weekly health checks from site
contacts and monthly data reviews from an analyst.

## Installation

CoAirSensor requires R 4.4.0 or later. Once CoAirSensor is available on
CRAN, install it with the following command.

``` r
install.packages("CoAirSensor")
```

To install from source, make Pandoc available to R so the installation
can build the user guides. Clone or download the source repository, then
run the following from its root directory. [Source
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

The introduction includes an offline installation check. Open the guides
in R individually or run `vignette(package = "CoAirSensor")` for the
list.

| Getting started | What it covers |
|----|----|
| `vignette("introduction", package = "CoAirSensor")` | Verify the installation and locate the main functions and project files. |
| `vignette("setting-up", package = "CoAirSensor")` | Configure the package, tracking workbook, and personnel list. |

The introduction links to the data workflow guides for downloads,
surveys, and reports. The methods guides explain the data model, anomaly
checks, and how to trace a finding back to its archive and workbook.

Function arguments and defaults are available in R help, for example
with `?CoAirSensor::setup_helper`. The source repository includes a demo
that downloads data and renders reports. [Sensor workflow
demo](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/packageHelperCode/userDemo.R)

## Development Sandbox

The sandbox guide covers a disposable installation, the offline test
suite, and the configuration for live checks. [Development Sandbox
source](https://github.com/silverfoxpt/RCommunityAirSensor/blob/main/vignettes/articles/development-sandbox.Rmd)

CoAirSensor is distributed under the MIT license. [Copyright information](LICENSE)
