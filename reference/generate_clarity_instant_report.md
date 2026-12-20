# Generate Clarity instant report

The Clarity instant report combines live device status with hourly
quality checks and coverage of the saved monthly archive.

## Usage

``` r
generate_clarity_instant_report(
  current_date = lubridate::now(tzone = "UTC"),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  records_root_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
  clarity_api_key = Sys.getenv("CLARITYAPI"),
  template_path = default_report_template("Report_ClarityTemplate.Rmd"),
  output_file = NULL,
  debug_turn_on = TRUE,
  status_threshold_seconds = 600,
  request_pause_seconds = 2,
  timezone = "Etc/GMT+5"
)
```

## Arguments

- current_date:

  Date or timestamp used to select the preceding month. Defaults to
  today in the report timezone. It also dates the output path. The
  selected month requires saved archive data.

- upload_root_folder:

  Character string specifying the root folder for report output.
  Defaults to the `UPLOAD_ROOT_FOLDER` environment variable.

- records_root_folder:

  Character string specifying the root folder containing
  `CAMNMonitorTracking.xlsx`. Defaults to the `RECORDS_ROOT_FOLDER`
  environment variable.

- clarity_api_key:

  Character string containing the Clarity API key. Defaults to the
  `CLARITYAPI` environment variable.

- template_path:

  Path to the R Markdown template. Defaults to the matching file in
  `REPORT_TEMPLATE_FOLDER` if configured and present, or the bundled
  Clarity instant-report template otherwise.

- output_file:

  Character string specifying the final PDF path. Defaults to a dated
  file under `upload_root_folder`.

- debug_turn_on:

  Logical indicating whether report debugging output should be enabled
  in the template. Defaults to `TRUE`.

- status_threshold_seconds:

  Numeric threshold in seconds for marking a device as online. Defaults
  to 600.

- request_pause_seconds:

  Numeric pause in seconds inserted after the status request. Defaults
  to 2.

- timezone:

  IANA timezone for the reporting month, plots and displayed timestamps.
  Defaults to fixed UTC-05:00 (`"Etc/GMT+5"`). Use `"America/New_York"`
  for Eastern time with daylight saving.

## Value

Invisibly returns `NULL`. The function writes the report PDF.

## Details

The function requests hourly history for the previous calendar month in
`timezone` and checks coverage against the corresponding UTC archive
month. It queries device status when the report runs, including for a
historical `current_date`. Maintenance and deployment records can help
interpret the hourly findings.

**File structure:**


    [UPLOAD_ROOT_FOLDER]/CSV/Instant-Report/YYYY-MM/
      Status of Clarity sensors - YYYY-MM-DD.pdf

## Error handling

Stops if required folders, credentials, the tracking workbook, or the
template are missing or invalid, or if the selected archive has no
usable data.

## See also

[`save_clarity_to_csv`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/save_clarity_to_csv.md),
[`read_monitor_info_from_monitor_tracking`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/read_monitor_info_from_monitor_tracking.md),
[`test_sensor_malfunction_result_report_clarity`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/test_sensor_malfunction_result_report_clarity.md),
[`test_full_headers_report_clarity`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/test_full_headers_report_clarity.md),
[`check_missing_data_report_clarity`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/check_missing_data_report_clarity.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires Clarity credentials, May archives, Pandoc, and LaTeX.
generate_clarity_instant_report(current_date = as.Date("2026-06-01"))
} # }
```
