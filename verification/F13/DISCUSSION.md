# F-13 Analytical reporting policies

## Descriptive-table cutoff

`generate_descriptive_stats_table()` applies `<= 500` to the requested field before computing the count, minimum, quartiles, and maximum. Both raw and calibrated daily PM2.5 tables and hourly NO2 tables call this helper. The same numeric limit therefore applies to PM2.5 in µg/m³ and NO2 in ppb. The reviewed public documentation and SOP v4 provide no rule for that table cutoff. The SOP's PM2.5 spike flag is part of the monthly QA review. [Helper](../../R/Analysis_HelperFunction.R#L471), [public documentation](../../man/generate_descriptive_stats_table.Rd), [PM2.5 template](../../inst/report-templates/Analysis_TemplatePM2_5.Rmd#L29), [NO2 template](../../inst/report-templates/Analysis_TemplateNO2.Rmd#L30), and [SOP v4 check](../F11/sop-v4-check.txt).

On 2026-12-11 (America/New_York), R 4.4.2 ran the helper from a temporary copy of the source at `d737d26`. The example supplied four daily PM2.5 values of 10, 20, 500, and 600 µg/m³ for one synthetic sensor. The generated table reported a count of 3, a median of 20, and a maximum of 500. The four supplied values have a count of 4, a median of `(20 + 500) / 2 = 260`, and a maximum of 600. The run exited 0 with locale startup warnings. [Example script](show_table_cutoff.R) and [recorded output](table-cutoff-example.txt).

The user approved keeping the cutoff and showing the reading and timestamp for each value above it below the corresponding graph. [Resolution](RESOLUTION.md).

## Plot limits

The original 0–60 plotting scale removed values outside that range before boxplot statistics and the mean line were calculated. An offline example supplied 10, 20, 30, and 90 µg/m³ at the same hour of day on four dates. The original plot calculated a median and mean of 20. The user approved computing medians using the above-range positive readings, keeping 60 as the displayed maximum, and listing the out-of-range high readings beneath the graph. With the correction, the plot reports a median of 25 and a mean of 37.5, and the note lists the 90 reading with its timestamp. [Original output](plot-limits-example.txt), [corrected output](plot-limits-after.txt), and [resolution](RESOLUTION.md#limit-the-plot-display-to-60).

## Timezone used by plots

The original analytical helpers used fixed UTC−05 for the date, weekday, and hour-of-day groupings. An offline example converts the same UTC clock time in winter and summer using the report's fixed offset and `America/New_York`. On July 15 at 04:30 UTC, the report's default yields July 14 at 23:30, while local Eastern time yields July 15 at 00:30. The user approved fixed UTC−05 as the default and a `timezone` argument for analysis and both instant reports. [Example](show_plot_timezones.R), [recorded output](plot-timezone-example.txt), and [resolution](RESOLUTION.md#choose-the-report-timezone).

## Reference monitors in raw boxplots

Both report introductions say that reference data appear on the calibrated series. The original paired boxplots passed the combined sensor and reference datasets to the helper for both series. A synthetic reference monitor with values in both fields produced a box for each series. The four recorded Clarity fixtures had reference rows with zero nonmissing raw PM2.5 or NO2 measurements. The user confirmed that reference monitors belong in calibrated results and requested a note at the top of the section. Both report templates and their plot builders now implement this policy. [PM2.5 template](../../inst/report-templates/Analysis_TemplatePM2_5.Rmd#L22), [NO2 template](../../inst/report-templates/Analysis_TemplateNO2.Rmd#L23), [original offline result](reference-boxplots-example.txt), and [resolution](RESOLUTION.md#report-reference-monitors-as-calibrated).
