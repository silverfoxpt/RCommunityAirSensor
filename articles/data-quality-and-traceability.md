# Data quality and traceability

A review of sensor data can draw on several records. The download log
tells the next run whether to retry the month. The archive holds the
measurements, and the instant report checks its files and hourly
coverage. The monthly survey captures the analyst’s interpretation and
any action the findings call for.

## Check the saved archive

`ClarityLog.csv` and `PurpleAirLog.csv` record the first date of the
downloaded UTC month under `OriginDate`. A `COMPLETED` row can follow a
successful download or a run for which the operator accepted partial
results. Accepted partial results stay in the archive, and a later
scheduled run skips the month. Use Table 3 and Table 3.1 in the instant
report to assess the files and readings for each sensor.

Table 3 checks whether it can associate daily and hourly archive files
with the device. The header check then looks for the required fields.
For PurpleAir these are the index, timestamp, temperature, humidity, and
three PM2.5 estimates. For Clarity the checklist contains datasource and
source identifiers, frequency, period timestamps, coordinates, and the
raw and value fields for PM2.5, NO2, internal temperature, and internal
relative humidity.

During manual review, compare the full filename with the archive month,
tracking workbook, and expected averaging frequency. Standard monitor
filenames contain the collection dates, provider code, device ID and
owner, site short code, and frequency. The PurpleAir filename also lists
the measurement codes. Appendix B shows up to five sampled rows per
device from the hourly archive, which help an analyst check whether the
values and units look plausible.

## Interpret hourly archive completeness

Table 3.1 measures coverage separately for each field in the hourly
archive. The denominator is the number of whole UTC hours in the
calendar month, including for a sensor that was deployed partway through
it. A covered hour has a valid timestamp on that grid and at least one
nonmissing measurement for the field. A zero counts as a measurement.
Multiple records at the same timestamp can contribute one covered hour.

The report shows the percentage missing as 100 times the difference
between expected and covered hours, divided by the expected hours. For a
small example, suppose four hours are expected starting at 00:00 UTC. In
the data below, 00:00 has a zero value, 01:00 has two records, and 02:00
has a missing value. The 03:30 record is off the hourly grid.

| Time (UTC) | PM2.5 (µg/m³) |
|------------|--------------:|
| 00:00      |             0 |
| 01:00      |            13 |
| 01:00      |            14 |
| 02:00      |            NA |
| 03:30      |            15 |

Two hours have a measurement, so the result is `"Miss: 50.00 %"`. The
report shows `Full` in green for complete fields. Yellow indicates
missing data with at least 75% coverage, and red indicates coverage
below 75% or an unavailable field. The month-long denominator gives
deployments a common basis for comparison. A maintenance activity record
can explain why a particular sensor has low coverage.

## Preserve the context for review

When documenting an issue, keep the measurement month, report reference
date and time zone, monitor identifier, and matching archive file
together. These details let a reviewer locate the original readings and
compare them with the screening summary. The instant report’s current
status reflects the provider response available when the report runs.
Keep the original report if that status is part of the evidence for a
historical review.

Qualtrics retrieval saves a response CSV and the corresponding question
descriptions. The report uses those files and the relevant tracking
workbook snapshot from `CSV/QATimeshift/` to associate responses with
monitors. When the monthly report processes responses for the current
survey month, issue findings can be carried forward in
`CSV/Imports/UnresolvedMonitor.csv`. The tracker records the origin
date, device ID, reason, and resolution status, which helps the next
analyst find the earlier issue. See
[`vignette("monthly-qa-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/monthly-qa-surveys.md)
for the review and reporting process.
