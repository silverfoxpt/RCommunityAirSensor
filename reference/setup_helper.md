# Configure a CoAirSensor project

The setup helper collects project paths and service credentials in
interactive R. It saves the selected settings and offers to prepare the
project folders and tracking workbook.

## Usage

``` r
setup_helper(testing = FALSE)
```

## Arguments

- testing:

  Logical. If `TRUE`, saves settings to `.RTestEnviron` in the working
  directory for development. The default saves settings to `.Renviron`
  in the home directory.

## Value

NULL (invisible). Function is called for its side effects.

## Details

On a rerun, setup adds missing settings and asks before replacing an
existing value. It preserves skipped settings and existing defaults. The
folder and workbook prompts use the paths accepted during that run.
Setup creates the tracking workbook only when it is missing.

`RECORDS_ROOT_FOLDER` holds `CAMNMonitorTracking.xlsx`.
`UPLOAD_ROOT_FOLDER` holds downloads, logs, survey files, and reports.
Restart R to load the new settings, then populate the workbook before
running a download or report.

After accepting `UPLOAD_ROOT_FOLDER`, setup asks whether to create
`CSV/Analysis-Report` under it. Monthly analysis reports use a `YYYY-MM`
subfolder and create their destination when needed.

Report templates are bundled with the package. To customize them, put
your `.Rmd` files in a folder using the bundled filenames and select
that folder during setup. Setup saves the folder as
`REPORT_TEMPLATE_FOLDER`. Reports use the bundled file when the selected
folder has no matching file. Choose the folder option and enter a blank
path to return to the bundled defaults.

For SMTP, create a key with email sending enabled under **Sending \> API
Keys** in SMTP2GO and verify your sender domain or email under **Sending
\> Verified Senders**. Enter the key and sender address when prompted.
See the SMTP2GO guides for [API
keys](https://support.smtp2go.com/hc/en-gb/articles/20733554340249-API-Keys)
and [verified
senders](https://support.smtp2go.com/hc/en-gb/articles/9150216032537-Verified-Senders-Sender-Domain-vs-Single-Sender-Emails).

## See also

[`setup_folder_and_file_structure()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_folder_and_file_structure.md),
[`setup_excel_file()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_excel_file.md)

## Examples

``` r
if (FALSE) { # \dontrun{
setup_helper()
setup_helper(testing = TRUE)  # For development only
} # }
```
