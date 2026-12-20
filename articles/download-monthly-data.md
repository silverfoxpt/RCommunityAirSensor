# Retrieving sensor observations

CoAirSensor reads the tracking workbook to select the monitors for each
provider, then writes monthly archives under `UPLOAD_ROOT_FOLDER`. Both
download functions use the calendar month before `current_date` in UTC.
The examples use December 1, 2026 to select November 2026. They require
the folders, workbook, and provider keys described in
[`vignette("setting-up", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/setting-up.md).

## Clarity

[`save_clarity_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_clarity_to_csv.md)
requests historical measurements by organization and writes separate
files for the tracked monitor and reference datasources. It uses
`CLARITYAPI` and requests daily and hourly aggregations by default. The
monthly analysis reports use both frequencies.

``` r

library(CoAirSensor)

save_clarity_to_csv(current_date = as.Date("2026-12-01"))
```

The example writes monitor data under
`CSV/Clarity/Clarity.2026-11-01.2026-11-30/` and reference data under
`CSV/Clarity-Reference/Clarity.2026-11-01.2026-11-30/`. Each row
identifies its datasource and the start and end of its averaging period.
Clarity uses different field names for hourly and daily PM2.5 and NO2
measurements. [Clarity metrics
dictionary](https://api-docs.clarity.io/v2/measurements/metrics-dictionary.html)

## PurpleAir

[`save_purpleAir_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_purpleAir_to_csv.md)
uses `PURPLEAPI` and requests 60-minute and 1,440-minute averages for
each eligible sensor index. The tracking workbook selects publicly
shared devices. Each file retains the sensor index and the UTC timestamp
along with the requested measurements.

``` r

library(CoAirSensor)

save_purpleAir_to_csv(current_date = as.Date("2026-12-01"))
```

The example writes both frequencies under
`CSV/PurpleAir/PurpleAir.2026-11-01.2026-11-30/`. The archive includes
the ATM, ALT, and CF=1 PM2.5 estimates. PurpleAir reports the
temperature inside the sensor housing in °F. [PurpleAir field
descriptions](https://community.purpleair.com/t/api-fields-descriptions/4652)

## Viewing the logs and data

Each provider writes a completion log to `CSV/Exports/`. The
`OriginDate` is the first day of the archived month, so November appears
as `2026-11-01` even when the downloader runs in December. `COMPLETED`
prevents later calls from downloading that month again. The following
example reads synthetic completion logs for both providers.

``` r

examples <- system.file("extdata", "sensor-examples", package = "CoAirSensor", mustWork = TRUE)
clarity_log <- read.csv(file.path(examples, "ClarityLog.csv"))
purpleair_log <- read.csv(file.path(examples, "PurpleAirLog.csv"))

knitr::kable(rbind(
  cbind(Provider = "Clarity", clarity_log),
  cbind(Provider = "PurpleAir", purpleair_log)
))
```

| Provider  | OriginDate | Complete  |
|:----------|:-----------|:----------|
| Clarity   | 2026-04-01 | COMPLETED |
| Clarity   | 2026-11-01 | COMPLETED |
| PurpleAir | 2026-04-01 | COMPLETED |
| PurpleAir | 2026-11-01 | COMPLETED |

The sample logs mark April and November complete for both providers. For
your own download, the same log files sit under
`file.path(Sys.getenv("UPLOAD_ROOT_FOLDER"), "CSV", "Exports")`.

The synthetic examples show four hourly rows in each provider’s archive
format, with PM2.5 in µg/m³. The Clarity rows show both ends of each
hourly period and the raw and value fields. The PurpleAir rows pair the
timestamp with its ATM and ALT estimates.

``` r

clarity_hourly <- read.csv(file.path(examples, "clarity-hourly.csv"))
knitr::kable(clarity_hourly, col.names = c("Start (UTC)", "End (UTC)", "Raw PM2.5", "PM2.5 value"))
```

| Start (UTC)          | End (UTC)            | Raw PM2.5 | PM2.5 value |
|:---------------------|:---------------------|----------:|------------:|
| 2026-11-01T00:00:00Z | 2026-11-01T01:00:00Z |       9.4 |         8.1 |
| 2026-11-01T01:00:00Z | 2026-11-01T02:00:00Z |      11.2 |         9.7 |
| 2026-11-01T02:00:00Z | 2026-11-01T03:00:00Z |      10.6 |         9.2 |
| 2026-11-01T03:00:00Z | 2026-11-01T04:00:00Z |       8.0 |         7.3 |

``` r

purpleair_hourly <- read.csv(file.path(examples, "purpleair-hourly.csv"))
knitr::kable(purpleair_hourly, col.names = c("Timestamp (UTC)", "ATM PM2.5", "ALT PM2.5"))
```

| Timestamp (UTC)      | ATM PM2.5 | ALT PM2.5 |
|:---------------------|----------:|----------:|
| 2026-11-01T00:00:00Z |      10.3 |       8.5 |
| 2026-11-01T01:00:00Z |      10.9 |       9.4 |
| 2026-11-01T02:00:00Z |       9.1 |       7.2 |
| 2026-11-01T03:00:00Z |       7.6 |       6.3 |

To inspect a month of project archives in R, pass a date in the data
month to the loader. The Clarity result groups hourly data under `Hour`
and daily data under `Day`. The PurpleAir result uses `PurpleAirHour`
and `PurpleAirDay`. These calls use your configured archive and workbook
paths.

``` r

library(CoAirSensor)

data_month <- as.Date("2026-11-01")
clarity <- load_data_from_month_clarity(data_month)
purpleair <- load_data_from_month_purpleAir(data_month)
names(clarity$Hour)
names(purpleair$PurpleAirHour)
```

### Incomplete downloads

The downloader finishes the remaining requests and lists any failures
before applying the incomplete-download mode. Set `AUTOMATIC_DOWNLOAD`
in the R session or pass `automatic_download` for a single call. Mode
names are case-sensitive.

| Mode | Action when a request fails |
|----|----|
| `AUTO_ACCEPT` | Saves available data and records `COMPLETED`, including when every request failed. |
| `AUTO_REJECT` | Leaves the archive and log untouched so the month can be retried. |
| `MANUAL` | Prompts for `Y` or `N` in interactive R. Non-interactive runs follow `AUTO_REJECT`. This is the default when `AUTOMATIC_DOWNLOAD` is unset. |

A completed month may still have gaps in the received measurements. The
archive coverage tables in
[`vignette("sensor-reports", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/sensor-reports.md)
show which sensors and fields have missing data.

## Inner workings

The completion log determines whether a month can run again. When the
month is eligible, the tracking workbook supplies the organization and
datasource identifiers for Clarity or sensor indices for PurpleAir. The
incomplete-download setting applies after both frequencies have been
attempted.

![The monthly download checks the completion log, requests daily and
hourly data, and writes the archive and log for runs accepted for
saving.](figures/workflow-download.svg)

The monthly download checks the completion log, requests daily and
hourly data, and writes the archive and log for runs accepted for
saving.
