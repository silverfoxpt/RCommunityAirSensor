# Data anomalies screening methods

An instant report evaluates the hourly history returned for each sensor
for the preceding reporting month. The checks identify timestamps and
measurements for an analyst to inspect. A spike can indicate a local
pollution event, a sensor problem, or an error in the reported value.
The time-series plots in Appendix A help the analyst compare a flag with
neighboring readings and records of site activity.

## Values above the spike cutoff

Each variable has an upper cutoff in the units reported by the provider.
The rule flags a value strictly above that cutoff, so a PM2.5 value of
100 µg/m³ is at the boundary and 101 µg/m³ is flagged. For Clarity PM2.5
and NO2, the instant report screens `.value`. For Clarity internal
temperature and relative humidity, it screens `.raw`. The PurpleAir
PM2.5 check screens the `pm2.5_atm` estimate.

| Variable                   | Clarity cutoff | PurpleAir cutoff |
|----------------------------|----------------|------------------|
| PM2.5                      | 100 µg/m³      | 100 µg/m³        |
| NO2                        | 100 ppb        | —                |
| Internal temperature       | 60 °C          | 140 °F           |
| Internal relative humidity | 101%           | 101%             |

The cutoffs are screening rules for hourly measurements. The fields and
averaging periods used in the archives and analysis reports are
described in
[`vignette("data-model-and-conventions", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/data-model-and-conventions.md).

## Timestamp gaps and duplicates

The report sorts each series by timestamp and compares it with the
expected hourly grid for the reporting month. An hour absent from the
series is a missing timestamp. A row with an `NA` measurement can still
supply a timestamp. The duplicate check counts each row with a timestamp
equal to the preceding row’s timestamp after sorting.

The following example uses a short synthetic PurpleAir series to show
the three counts. There are two rows at 01:00 UTC, one of which crosses
the PM2.5 cutoff. The 02:00 timestamp is absent, and the row at 03:00
has an unavailable measurement.

| Time (UTC) | PM2.5 (µg/m³) |
|------------|--------------:|
| 00:00      |            88 |
| 01:00      |           100 |
| 01:00      |           101 |
| 03:00      |            NA |

The screening counts one spike, one missing timestamp, and one
duplicate. Use
[`generate_purple_air_instant_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/generate_purple_air_instant_report.md)
to screen a project’s readings.

## Repeated values and dominant trends

The flat-run check groups consecutive equal readings, including runs of
zeros or missing measurements. A change in the value or a timestamp gap
of more than one elapsed hour starts a new run. The report flags a run
when the first and last timestamps span more than 12 elapsed hours. For
example, a reading repeated each hour from 00:00 through 12:00 spans
exactly 12 hours. If it is still repeated at 13:00, the run crosses the
threshold. The report applies this check to PM2.5 and temperature for
both providers and to NO2 for Clarity.

The dominant-trend check counts increases and decreases between
successive rows. It divides each count by the total number of rows,
including the first row. Equal values and comparisons involving missing
values contribute to the denominator only. A direction is flagged at 95%
or more. For example, 19 increases in a 20-row series meet the
threshold. The calculation uses the whole series for that field.

## Read the screening summary

In the hourly screening table, green indicates that the rules found no
issue. A timestamp gap on its own is yellow if at least 75% of the
expected timestamps are present. The cell is red for greater timestamp
loss, for another flagged pattern, or when the report has no data for
the check. Archive completeness uses a separate count for each
measurement field, described in
[`vignette("data-quality-and-traceability", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/data-quality-and-traceability.md).

The monthly QA survey can record an analyst’s interpretation of a flag
and the follow-up it requires. See
[`vignette("monthly-qa-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/monthly-qa-surveys.md)
for that workflow.
