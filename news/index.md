# Changelog

## CoAirSensor 1.0.0

## CoAirSensor 0.1.0

CoAirSensor requires R 4.4.0 or later.

- [`setup_helper()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_helper.md)
  prepares the records and upload folders. Rerunning setup preserves the
  existing tracking workbook.
- [`save_clarity_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_clarity_to_csv.md)
  and
  [`save_purpleAir_to_csv()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_purpleAir_to_csv.md)
  archive daily and hourly measurements by UTC calendar month. An
  operator or a configured unattended mode can decide whether to retain
  partial results from an incomplete download.
- The instant report functions summarize sensor status and archive
  completeness.
  [`render_monthly_analysis_reports()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/render_monthly_analysis_reports.md)
  produces PM2.5 and NO2 reports from monthly archives. The guides
  describe how to trace report results back to the source files.
- The Qualtrics workflows update templates and distribute weekly site
  health checks and monthly QA surveys. Weekly template updates save or
  reuse a tracking workbook snapshot for the survey month.
  [`qualtrics_generate_weekly_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_generate_weekly_report.md)
  and
  [`qualtrics_generate_monthly_report()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_generate_monthly_report.md)
  produce PDFs from saved responses and can send them through SMTP2GO.
- The download guide uses synthetic examples to show archive formats.
  The reporting and survey guides include report excerpts with
  identifying details covered, omitted, or replaced with generic labels.

The reference lists the public setup, archive, reporting, and survey
functions. Scripts written against the development version can use the
corresponding workflow functions to replace calls to internal parsing,
plotting, or service helpers.
