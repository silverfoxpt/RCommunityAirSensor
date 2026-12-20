# Setting up

## Components

All workflows share two project folders. The records folder holds the
tracking workbook, and the upload folder holds measurements, logs, and
outputs under `CSV/`. A project that archives measurements from one
provider can start with that provider’s API key and the tracking
workbook. Survey administration and PDF delivery use additional
services.

| Workflow | What to configure |
|----|----|
| Clarity or PurpleAir downloads | A tracking workbook and the provider’s API key. Set `CLARITYAPI` for Clarity or `PURPLEAPI` for PurpleAir. |
| Instant reports | A saved archive and API credentials for the provider being reviewed. The bundled PDF templates use Pandoc and LaTeX. |
| Monthly analysis reports | Saved Clarity and PurpleAir archives and the Clarity reference archive folder for the selected month. The bundled PDF templates use Pandoc and LaTeX. |
| Monthly or weekly surveys | A Qualtrics account, API key, hosted template, and distribution settings. The monthly workflow also needs an analyst in `MainPersonnel.csv`. The weekly workflow reads site contacts from the workbook. |
| Email delivery of survey reports | An SMTP2GO key and verified sender address when you call the report function with `send_email = TRUE`. Both report functions can write a local PDF with `send_email = FALSE`. |

The PDF functions look for an optional `REPORT_TEMPLATE_FOLDER` when a
project uses customized report templates. They use the bundled template
when the configured folder has no matching file. Installation and
workflow overviews are in
[`vignette("introduction", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/introduction.md).
PDF prerequisites are covered in
[`vignette("sensor-reports", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/sensor-reports.md).

## Configure the project with `setup_helper()`

Run
[`CoAirSensor::setup_helper()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/setup_helper.md)
in an interactive R session and select the services you use. The helper
saves the settings in `.Renviron` in your home directory. It creates the
standard upload folders and CSV headers when you accept the upload path.
It also asks whether to create `CSV/Analysis-Report/` at setup time. The
first analysis run can create that folder.

When you accept the records path, setup creates
`CAMNMonitorTracking.xlsx` if the file is missing. Rerunning setup on an
existing project preserves its tracking workbook. Use the validation
commands below to check the workbook’s structure before running a
download or report.

Here is an example `.Renviron` for a project that uses both sensor
providers, both surveys, and email delivery. The paths and credentials
are illustrative. The six `WEEKLY_QUALTRICS_TEMPLATE_*` settings are the
question IDs setup supplies when those settings are absent. Check them
against the imported weekly template before updating it.

``` text
PURPLEAPI=replace-with-purpleair-key
CLARITYAPI=replace-with-clarity-key
QUALTRICS_API_KEY=replace-with-qualtrics-key
QUALTRICS_LIBRARY_ID=replace-with-library-id
QUALTRICS_MESSAGE_ID=replace-with-invitation-message-id
QUALTRICS_REMINDER_MESSAGE_ID=replace-with-reminder-message-id
QUALTRICS_MAILINGLIST_ID=replace-with-mailing-list-id
QUALTRICS_DIRECTORY_ID=replace-with-directory-id
QUALTRICS_WEEKLY_TEMPLATE_ID=replace-with-weekly-survey-id
QUALTRICS_MONTHLY_TEMPLATE_ID=replace-with-monthly-survey-id
SMTP_API=replace-with-smtp2go-key
SMTP_SENDER=reports@example.test
UPLOAD_ROOT_FOLDER=D:/Monitoring/output
RECORDS_ROOT_FOLDER=D:/Monitoring/records
REPORT_TEMPLATE_FOLDER='D:/Monitoring/templates'
QUALTRICS_BASE_URL=usf.az1.qualtrics.com
WEEKLY_QUALTRICS_TEMPLATE_PA_Q1_ID=QID20
WEEKLY_QUALTRICS_TEMPLATE_PA_Q2_ID=QID31
WEEKLY_QUALTRICS_TEMPLATE_PA_Q3_ID=QID24
WEEKLY_QUALTRICS_TEMPLATE_CL_Q1_ID=QID6
WEEKLY_QUALTRICS_TEMPLATE_CL_Q2_ID=QID10
WEEKLY_QUALTRICS_TEMPLATE_CL_Q3_ID=QID11
```

The survey creation functions use the USF Qualtrics host. Retrieval
reads the session’s `QUALTRICS_BASE_URL`. For the template and
distribution functions that expose a `base_url` argument, that argument
controls the host. The invitation workflows create mailing lists in the
configured directory.

| Qualtrics template  | QSF file         |
|---------------------|------------------|
| Monthly data review | Download pending |
| Weekly health check | Download pending |

When a QSF is available, import it in your Qualtrics account and enter
the imported survey’s ID as the corresponding template ID. Align
`MonthlyUpdateQuestion.csv` or `WeeklyUpdateQuestion.csv` in
`CSV/Imports/` with the template’s question IDs and export tags. The
weekly updater also uses the six question IDs from `.Renviron` by
default. [Qualtrics instructions for importing a
survey](https://www.qualtrics.com/support/survey-platform/survey-module/survey-tools/import-and-export-surveys/)

Restart R after setup so the session loads the saved settings. The
following checks use the selected roots and report missing folders,
files, or workbook headers when the layout is incomplete. Keep the CSV
files and column headers created by setup even if your project leaves
some of the files empty.

``` r

CoAirSensor::check_folder_and_file_structure(
  Sys.getenv("UPLOAD_ROOT_FOLDER"), debug = TRUE
)
CoAirSensor::check_excel_file(Sys.getenv("RECORDS_ROOT_FOLDER"), debug = TRUE)
```

## Monitor tracking sheet

The workbook validator expects three worksheets with their headers in
row 2, starting at column A. Keep the headers in the order shown below.
Even when a workflow has no reference stations or site contacts, the
validator expects the corresponding sheet and headers. The example rows
follow the formats in the sample project workbook, with example
identifiers, locations, and contact details substituted. Keep
maintenance activity history as a separate operational record for the
analyst’s monthly review.

### `MonitorStatus`

`MonitorStatus` connects each sensor to its site. Clarity selection uses
the label, API ID, and organization ID. PurpleAir selection uses the
label and sensor index, with a sharing setting that contains lowercase
`public`. The survey readers use the same sharing rule and require a
site short code of at least three characters.

| Column | Format | When a value is needed |
|----|----|----|
| `Label` | Text beginning with `CN` for Clarity or `PA` for PurpleAir | Required for provider selection. |
| `Type` | Model text such as `Clarity Node-S` or `PurpleAir II` | Required for survey grouping. The model text for survey use includes `Clarity` or `PurpleAir` with that capitalization. |
| `Hardware ID` | Text from the device label or inventory | Optional inventory metadata. |
| `API ID` | Clarity device ID beginning with `D`, or a PurpleAir sensor index of four to six digits | Required to associate a sensor with measurements and survey answers. Preserve all digits, preferably in a text cell. |
| `Dashboard/API Organization ID` | Clarity organization ID of at least six characters | Required for Clarity. PurpleAir rows can leave it blank. |
| `Location Short Code` | Site identifier stored as text | Required for survey selection and site matching. Use at least three characters for surveys and the same code in related worksheets. |
| `Deployed Site Location` | Site name as text | Fill in for report labels and survey matrix rows. The analysis recognizes `park` in a site name, ignoring case. Keep commas out of names used in survey matrix rows. |
| `Data Sharing Setting` | Text such as `public` or `public PM2.5` | A value containing lowercase `public` is required for PurpleAir and survey selection. |
| `Owner` | Short text identifying the owner | Fill in to identify ownership in the archive filenames. |

| Label | Type | Hardware ID | API ID | Dashboard/API Organization ID | Location Short Code | Deployed Site Location | Data Sharing Setting | Owner |
|----|----|----|----|----|----|----|----|----|
| CN-01 | Clarity Node-S | HW-C01 | DEXAMPLE01 | DEMO01 | CTR | Community Center | public PM2.5 | Network |
| PA-02 | PurpleAir II | HW-P02 | 500123 |  | PK1 | Riverside Park | public | Network |

The automated Clarity selection can include a co-located row without a
public sharing setting. The survey templates select publicly shared
monitors using the workbook’s sharing field.

### `ReferenceSiteData`

This sheet identifies the reference stations used in the Clarity archive
and analysis. A short code shared with a monitor row identifies a
co-located sensor. Projects without reference stations can leave the
rows empty.

| Column | Format | When a value is needed |
|----|----|----|
| `Datasource ID` | Clarity reference datasource identifier as text | Required for a reference row to be read and matched to its measurements. |
| `Site Name` | Reference station name as text | Fill in for site labels in analysis. |
| `Short Code` | Site identifier as text | Required for co-location matching. Use the corresponding monitor’s `Location Short Code`. |
| `Collect PM2.5` | Collection note such as `Yes` or `No` | Optional reference metadata. |
| `Collect NO2` | Collection note such as `Yes` or `No` | Optional reference metadata. |

| Datasource ID | Site Name        | Short Code | Collect PM2.5 | Collect NO2 |
|---------------|------------------|------------|---------------|-------------|
| REF-DEMO-01   | Community Center | CTR        | Yes           | No          |

### `SitesAndHosts`

The weekly survey uses site short codes and contact email addresses from
a monthly workbook snapshot. A matching short code links a host to every
monitor assigned to that site.

| Column | Format | When a value is needed |
|----|----|----|
| `Long Name of Location` | Full site name as text | Optional site metadata. |
| `Dashboard/Map Location Name` | Display name as text | Optional site metadata. |
| `Short Code` | Site identifier as text, at least three characters | Required for weekly contact selection and matching to `MonitorStatus`. |
| `Host Contact Person` | Name as text, with the given and family names in the first two words | Fill in for weekly invitations. The roster reader uses those two words as `FirstName` and `LastName`. |
| `Host Title` | Job or contact title as text | Optional contact metadata. |
| `Email` | Email address as text | Required for a weekly invitation. |
| `Cellphone` | Phone number as text | Optional contact metadata. |

| Long Name of Location | Dashboard/Map Location Name | Short Code | Host Contact Person | Host Title | Email | Cellphone |
|----|----|----|----|----|----|----|
| Riverside Park Community Site | Riverside Park | PK1 | Robin Example | Site contact | <robin@example.test> |  |

## Personnel list

`CSV/Imports/MainPersonnel.csv` under the upload folder identifies the
monthly analyst and the recipients of emailed reports. Use one row per
person and keep the headers in the order shown. `FirstName` and
`LastName` are text fields for the recipient’s name, and `Email` is the
address used for distribution and response matching. The workflow
selects recipients by the exact `Role` value.

| Role | Where it is used |
|----|----|
| `Analyst` | The monthly QA invitation and report. Use one analyst row for the monthly workflow. |
| `Maintainer` or `Admin` | Report delivery when the monthly or weekly report is sent by email. |

``` csv
FirstName,LastName,Email,Role
Dana,Example,dana@example.test,Analyst
Alex,Example,alex@example.test,Admin
```

The default weekly invitation list comes from `SitesAndHosts` in the
workbook snapshot. See
[`vignette("monthly-qa-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/monthly-qa-surveys.md)
and
[`vignette("weekly-community-surveys", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/weekly-community-surveys.md)
for the survey steps that use these records.
