# F-13 Analytical reporting policies

## Descriptive-table cutoff

`generate_descriptive_stats_table()` applies `<= 500` to the requested field before computing the count, minimum, quartiles, and maximum. Both raw and calibrated daily PM2.5 tables and hourly NO2 tables call this helper. The same numeric limit therefore applies to PM2.5 in µg/m³ and NO2 in ppb. The reviewed public documentation and SOP v4 provide no rule for that table cutoff. The SOP's PM2.5 spike flag is part of the monthly QA review. [Helper](../../R/Analysis_HelperFunction.R#L471), [public documentation](../../man/generate_descriptive_stats_table.Rd), [PM2.5 template](../../data-raw/Analysis_TemplatePM2_5.Rmd#L29), [NO2 template](../../data-raw/Analysis_TemplateNO2.Rmd#L30), and [SOP v4 check](../F11/sop-v4-check.txt).

On 2026-12-11 (America/New_York), R 4.4.2 ran the helper from a temporary copy of the source at `d737d26`. The example supplied four daily PM2.5 values of 10, 20, 500, and 600 µg/m³ for one synthetic sensor. The generated table reported a count of 3, a median of 20, and a maximum of 500. The four supplied values have a count of 4, a median of `(20 + 500) / 2 = 260`, and a maximum of 600. The run exited 0 with locale startup warnings. [Example script](show_table_cutoff.R) and [recorded output](table-cutoff-example.txt).

The user approved keeping the cutoff and showing the reading and timestamp for each value above it below the corresponding graph. [Resolution](RESOLUTION.md).

## Plot limits

The 0–60 plotting scale removes values outside that range before boxplot statistics and the mean line are calculated. An offline example supplied 10, 20, 30, and 90 µg/m³ at the same hour of day on four dates. The plot calculated a median and mean of 20. The four measurements have a median of 25 and a mean of 37.5. The display and statistical treatment are awaiting the user's decision. [Plot helper](../../R/Analysis_HelperFunction.R#L722), [example script](show_plot_limits.R), and [recorded output](plot-limits-example.txt).
