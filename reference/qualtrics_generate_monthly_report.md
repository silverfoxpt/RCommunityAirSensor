# Qualtrics monthly — generate and send PDF report

Generates a monthly Qualtrics Data QA PDF from saved responses.
Optionally emails the report to the Maintainer and Admin roles in the
personnel roster.

## Usage

``` r
qualtrics_generate_monthly_report(
  upload_root_folder = Sys.getenv("UPLOAD_ROOT_FOLDER"),
  rmd_template = default_report_template("Qualtrics_Monthly_SurveyReportTemplate.Rmd"),
  smtp_api = Sys.getenv("SMTP_API"),
  smtp_sender = Sys.getenv("SMTP_SENDER"),
  send_email = FALSE,
  current_date = Sys.Date()
)
```

## Arguments

- upload_root_folder:

  Character. Root folder used for saving the PDF and imports. Defaults
  to `Sys.getenv("UPLOAD_ROOT_FOLDER")`.

- rmd_template:

  Path to the R Markdown template. Defaults to the matching file in
  `REPORT_TEMPLATE_FOLDER` if configured and present, or the bundled
  monthly Qualtrics template otherwise.

- smtp_api:

  Character. API key for SMTP provider. Defaults to
  `Sys.getenv("SMTP_API")`.

- smtp_sender:

  Character. Sender email address. Defaults to
  `Sys.getenv("SMTP_SENDER")` or a redacted placeholder if unset.

- send_email:

  Logical. Whether to send the email. Defaults to `FALSE`.

- current_date:

  Date used to select the reporting month. Defaults to today. Earlier
  months require saved response and question files and a monitor
  snapshot for the selected month.

## Value

Invisibly returns `NULL`. The function writes the report and, when
requested, sends it and records delivery acceptance.

## Details

The PDF is written to
`CSV/Qualtrics/Monthly/Reports/DataQAReport - YYYY-MM-01.pdf` under the
upload folder. A current-month run also updates
`CSV/Imports/UnresolvedMonitor.csv`. A historical run reads the tracker
for report context. A `SendReport` entry is written only after SMTP2GO
confirms acceptance.

**File structure:**


    [upload_root_folder]/CSV/Qualtrics/Monthly/Reports/

## Error handling

The function stops with clear messages if required data is missing, if
the RMarkdown render fails, or if email sending fails (helper email
functions are expected to signal errors).

## See also

[`qualtrics_concentrate_monthly_data_from_responses`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_concentrate_monthly_data_from_responses.md)

## Examples

``` r
if (FALSE) { # \dontrun{
qualtrics_generate_monthly_report()
} # }
```
