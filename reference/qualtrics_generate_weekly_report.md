# Generate and send the weekly Qualtrics sensor report (PDF)

This workflow collects the weekly consolidated Qualtrics data (via
[`qualtrics_concentrate_data_from_responses_weekly()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_concentrate_data_from_responses_weekly.md)),
renders a PDF report from an R Markdown template, optionally emails the
PDF to maintainers/admins, and writes an entry to the weekly action log
to avoid duplicate sends.

## Usage

``` r
qualtrics_generate_weekly_report(
  current_date = Sys.Date(),
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  smtp_api = Sys.getenv("SMTP_API"),
  smtp_sender = Sys.getenv("SMTP_SENDER"),
  rmd_template = default_report_template("Qualtrics_Weekly_SurveyReportTemplate.Rmd"),
  send_email = FALSE
)
```

## Arguments

- current_date:

  Date used to determine week bounds. Defaults to
  [`Sys.Date()`](https://rdrr.io/r/base/Sys.time.html).

- upload_root_folder:

  Character string. Root folder where reports will be written. Defaults
  to the `UPLOAD_ROOT_FOLDER` environment variable.

- smtp_api:

  Character string. SMTP API key used for sending email when
  `send_email = TRUE`. Defaults to `SMTP_API` environment variable.

- smtp_sender:

  Character string. Sender email address used by the SMTP service.
  Defaults to `SMTP_SENDER` environment variable.

- rmd_template:

  Path to the R Markdown template. Defaults to the matching file in
  `REPORT_TEMPLATE_FOLDER` if configured and present, or the bundled
  weekly Qualtrics template otherwise.

- send_email:

  Logical. If `TRUE`, submit the rendered PDF to SMTP2GO for the
  Maintainer and Admin recipients. Defaults to `FALSE`.

## Value

Invisibly returns `NULL`. The function writes the PDF and records a
`SendReport` action after a requested email is accepted.

## Details

**Run:**

1.  Calls
    [`qualtrics_concentrate_data_from_responses_weekly()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_concentrate_data_from_responses_weekly.md)
    to obtain a data bundle.

2.  Renders the report from `rmd_template` using R Markdown.

3.  Sends the generated PDF to responsible personnel (unless
    `recipients` is provided).

4.  Records the `SendReport` action in the weekly log to prevent
    re-send.

**File structure:**


    [upload_root_folder]/CSV/Qualtrics/Weekly/Reports/
      WeeklyCommunitySensorReport - YYYY-MM-DD.pdf

## Error handling

Stops with informative messages when required inputs or folders are
missing. Creates target folders when necessary.

## See also

[`qualtrics_concentrate_data_from_responses_weekly`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_concentrate_data_from_responses_weekly.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_generate_weekly_report()
} # }
```
