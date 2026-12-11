# F-05: Clarity temperature units

Date: 2026-12-10 (America/New_York). Baseline: `26c4f52235772e2c78693d18d0452f3b9495a102`; worktree initially clean. This document preserves the pre-decision explanation. The user subsequently chose Celsius; [RESOLUTION.md](RESOLUTION.md) records implementation and executed verification under REQ-F05-001.

## Confirmed discrepancy

Clarity's [v2 metrics dictionary](https://api-docs.clarity.io/v2/measurements/metrics-dictionary.html), re-opened on this date, defines `temperatureInternal1HourMean` and `temperatureInternal24HourMean` in degrees Celsius. The repository's report path does not convert these values:

- `R/Download_HelperClarity.R:421-424`: returns the fetched CSV; `split_clarity_data_by_datasource()` partitions it without temperature conversion.
- `R/Report_GenerateClarity.R:154-166,221`: transforms timestamps, then passes `temperatureInternal1HourMean.raw` to the malfunction helper. The same data reaches `RecentSensorData` at line 315.
- `R/Report_HelperClarity.R:79,115-116`: defaults `temperature_threshold` to 140 and flags values strictly above that number.
- `data-raw/Report_ClarityTemplate.Rmd:138-141,308-309`: plots the unconverted temperature column but labels it degrees Fahrenheit.

The project draft describes a 140 degrees Fahrenheit spike cutoff (page 5, "Spike detection"; indexed in [DOCUMENTATION_EVIDENCE.md](../DOCUMENTATION_EVIDENCE.md)). Approval/effective authority of that draft is not established. The generic helper documentation states 140 without specifying a unit. The mismatch is confirmed by source/provider documentation; the intended threshold and reporting-unit policy still need the user's decision.

## Minimal numeric explanation

Using the standard conversion F = C * 9/5 + 32:

| API reading | Equivalent Fahrenheit | Current source-level implication |
| --- | --- | --- |
| 25 degrees C | 77 degrees F | Plot uses 25 on an axis labeled degrees F |
| 70 degrees C | 158 degrees F | Spike comparison `70 > 140` is false, although 158 exceeds the draft's 140 degrees F cutoff |

These are arithmetic/source implications, not an executed test or rendered report. If the draft cutoff is approved, its Celsius equivalent is exactly 60 degrees C, with the current strict comparison requiring greater than 60.

## Decision alternatives and limits

1. Retain Fahrenheit reporting and the draft's 140 degrees F cutoff; convert a report-local temperature series before both screening and plotting, retaining original API/archive values in Celsius. Document the exported helper's unit contract to avoid ambiguity for direct callers.
2. Retain Celsius through screening/reporting; approve the equivalent 60 degrees C cutoff and correct labels, documentation and temperature plot scale for that choice.
3. Select a different documented cutoff or defer confirmation. No scientific cutoff will be invented from the implementation.

The template also fixes the temperature plot range at 0 to 135 (`get_lineplot_info()` line 46; `ylim()` line 152). Plot clipping is an existing related limitation: conversion alone does not establish a correct display range. A Celsius choice also requires an explicit display-scale decision. Constant-run equality and trend direction have no numeric tolerance in this helper; exact positive affine conversion preserves their mathematical meaning, but implementation still needs regression verification if changed.

An independent read-only call-chain review corroborated the unit/threshold/label mismatch. No new tests, runtime example, full suite, PDF, production data access or service request was executed for this explanation. Only public provider documentation was accessed. F-04B remains pending separately.
