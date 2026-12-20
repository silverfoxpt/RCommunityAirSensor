# Render monthly analysis reports

The monthly analysis reports summarize archived PM2.5 and NO2
measurements across site groups.

## Usage

``` r
render_monthly_analysis_reports(
  start_date_of_month = .workflow_now(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  pm25_template_path = default_report_template("Analysis_TemplatePM2_5.Rmd"),
  no2_template_path = default_report_template("Analysis_TemplateNO2.Rmd"),
  debug_turn_on = TRUE,
  records_folder = Sys.getenv("RECORDS_ROOT_FOLDER"),
  timezone = "Etc/GMT+5"
)
```

## Arguments

- start_date_of_month:

  One Date, date string, or timestamp in the data month. Defaults to
  today in `timezone`. Dates in the future raise an error.

- upload_root_folder:

  Character string specifying the root upload folder. Defaults to
  `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- pm25_template_path:

  Path to the PM2.5 R Markdown template. Defaults to the matching file
  in `REPORT_TEMPLATE_FOLDER` if configured and present, or the bundled
  PM2.5 template otherwise.

- no2_template_path:

  Path to the NO2 R Markdown template. Uses the same folder and bundled
  fallback as `pm25_template_path`.

- debug_turn_on:

  Logical value passed to the report templates.

- records_folder:

  Folder containing CAMNMonitorTracking.xlsx. Defaults to
  `Sys.getenv("RECORDS_ROOT_FOLDER")`.

- timezone:

  IANA timezone for report dates, grouping and timestamp labels.
  Defaults to fixed UTC-05:00 (`"Etc/GMT+5"`). Use `"America/New_York"`
  for Eastern time with daylight saving.

## Value

An invisible list with the combined analysis `data` and the output paths
`pm25_output` and `no2_output`.

## Details

The renderer reads daily and hourly CSVs from the Clarity monitor,
Clarity reference, and PurpleAir archive folders for the selected month.
It joins measurements to the tracking workbook by device or station ID
before rendering descriptive statistics and plots from the local data.

The selected month in `timezone` names the output folder,
`CSV/Analysis-Report/YYYY-MM`, under the upload root. The renderer
creates the folder if needed and writes `Analysis_TemplatePM2_5` and
`Analysis_TemplateNO2` with the extension specified by each template.
The bundled templates produce PDFs.

**File structure:**


    upload_root_folder/
    `-- CSV/
        |-- Analysis-Report/
        |   `-- YYYY-MM/
        |-- Clarity/
        |   `-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
        |-- Clarity-Reference/
        |   `-- Clarity.YYYY-MM-DD.YYYY-MM-DD/
        `-- PurpleAir/
            `-- PurpleAir.YYYY-MM-DD.YYYY-MM-DD/

## Error handling

The function stops with clear messages if the upload root is missing,
the report templates cannot be found, the monthly data folders cannot be
read, or the output folder cannot be created.

## See also

[`load_data_from_month_clarity`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_clarity.md),
[`load_data_from_month_purpleAir`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/load_data_from_month_purpleAir.md),
[`duplicate_data`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/duplicate_data.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Requires May archives, the tracking workbook, Pandoc, and LaTeX.
reports <- render_monthly_analysis_reports(as.Date("2026-05-01"))
reports$pm25_output
} # }
```
