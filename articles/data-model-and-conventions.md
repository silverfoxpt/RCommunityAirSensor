# Data model and conventions

CoAirSensor stores observations in monthly provider archives and reads
the tracking workbook for device and site information. The provider’s
identifier specifies which instrument or reference station supplied a
measurement. The site short code connects records for instruments that
share a location, for example a sensor and a co-located reference
station.

## Devices, sites, and archive rows

Each Clarity archive row represents one reporting period for a
datasource. The download separates monitor data under `CSV/Clarity/`
from reference station data under `CSV/Clarity-Reference/`. The
archive’s `datasourceId` corresponds to the monitor’s `API ID` in the
tracking workbook, or to `Datasource ID` on the reference site sheet.
Clarity also supplies `sourceId` and `sourceType` fields. Use
`datasourceId` to match the observation to the workbook.

PurpleAir archive rows carry a four- to six-digit `sensor_index` and a
`time_stamp`. The workbook’s `API ID` contains that sensor index. The
analysis loader reads the index from the archive filename, uses it as
the list key, and adds it as `datasourceId` to the in-memory table. It
also copies `time_stamp` into `startOfPeriod` for the analysis reports.
The workbook column formats are described in
[`vignette("setting-up", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/setting-up.md).

The Clarity and PurpleAir loaders return separate daily and hourly lists
keyed by device or datasource ID. Analysis joins these lists to the
tracking records by ID. A sensor receives the `Co-located` label when
its site short code matches a short code on the reference site sheet.
For other monitors, the package checks whether the site name contains
`park` to assign the `Park` or `Non-park` group. The group labels depend
on how the workbook describes the sites.

## Calendar months and time zones

The download functions request the calendar month before `current_date`
in UTC. The archive folder includes the first and last UTC dates of that
month. November 2026 contains 720 expected hourly timestamps, from
November 1 at 00:00 through November 30 at 23:00 UTC. The request uses
midnight at the start of December as its end boundary.

``` r

CoAirSensor::previous_month_bounds(
  as.Date("2026-12-01"),
  nextMonth = TRUE
)
```

    ## $start
    ## [1] "2026-11-01T00:00:00Z"
    ## 
    ## $end
    ## [1] "2026-12-01T00:00:00Z"

Clarity records `startOfPeriod` and `endOfPeriod`, with the frequency
given by `outputFrequency`. PurpleAir archives store the provider’s
`time_stamp` in UTC. The download requests 60-minute and 1,440-minute
averages for PurpleAir and hourly and daily reports for Clarity by
default. The filename identifies the frequency when the package reads an
archive.

An instant report checks its preceding calendar month in the reporting
time zone. The same report checks the CSV archive against the UTC
calendar month. The default report time zone is a fixed UTC−05:00.
`timezone = "America/New_York"` follows Eastern daylight saving time, so
plots and groupings use the local clock and an hour can repeat or be
skipped on a clock-change day.

## Measurement fields and units

Clarity field names distinguish the measurement, averaging period, and
provider attribute. For example, `pm2_5ConcMass1HourMean.raw` contains
the hourly sensor estimate and `pm2_5ConcMass1HourMean.value` contains
Clarity’s cloud-calibrated value when available. For metrics that
Clarity reports directly, such as internal temperature and humidity,
`.value` and `.raw` describe the same measurement. A reference station’s
`.value` comes from the reference provider. Clarity can include a
`.status` field that describes how a value was produced. [Clarity metric
attributes](https://api-docs.clarity.io/v2/measurements/metrics.html)

| Measurement | Clarity hourly field prefix and unit | PurpleAir archive field and unit |
|----|----|----|
| PM2.5 mass concentration | `pm2_5ConcMass1HourMean`, µg/m³ | `pm2.5_atm`, `pm2.5_alt`, and `pm2.5_cf_1`, µg/m³ |
| Nitrogen dioxide (NO2) | `no2Conc1HourMean`, ppb | — |
| Internal temperature | `temperatureInternal1HourMean`, °C | `temperature`, °F |
| Internal relative humidity | `relHumidInternal1HourMean`, % | `humidity`, % |

The corresponding Clarity daily field prefixes contain `24HourMean`.
PurpleAir’s PM2.5 fields are different estimates derived from the sensor
channels. Its temperature and humidity fields describe conditions inside
the sensor housing. [Clarity metrics
dictionary](https://api-docs.clarity.io/v2/measurements/metrics-dictionary.html)
· [PurpleAir field
descriptions](https://community.purpleair.com/t/api-fields-descriptions/4652)

For the monthly PM2.5 analysis, CoAirSensor copies PurpleAir’s
`pm2.5_atm` and `pm2.5_alt` into the `.raw` and `.value` columns used by
the combined plots. The originals remain in the tables. PurpleAir
identifies the default `pm2.5_alt` estimate as ALT-CF3. These column
aliases let the reports plot the provider-specific series side by side.
Interpret comparisons in light of the original provider field and the
averaging period. [PurpleAir PM2.5
variants](https://community.purpleair.com/t/what-is-the-difference-between-cf-1-atm-and-alt/6442)

The two hourly sample extracts in
[`vignette("download-monthly-data", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/download-monthly-data.md)
show the timestamp and PM2.5 columns for each provider. To compare
measurements across providers, align the averaging periods and use the
workbook’s site short codes to identify the corresponding sites.
