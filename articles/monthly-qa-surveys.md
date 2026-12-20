# Monthly quality assurance surveys

## Introduction

The monthly quality assurance (QA) survey records the analyst’s review
of sensor health, archive coverage, and issues that need follow-up. Once
the download and instant reports are available, the analyst compares
those reports with the tracking workbook and records decisions in the
survey. The resulting QA report groups those decisions by monitor so the
next review can follow up on open issues.

The survey month identifies the Qualtrics workflow. In the December 2026
sample, the December survey records a review of November measurements.
The archive and instant report functions use their own date arguments to
select those measurements.

## Update the template, create, and send the survey

The workflow uses one `Analyst` from `CSV/Imports/MainPersonnel.csv`, a
populated tracking workbook, and a hosted monthly Qualtrics template.
The template question IDs and export tags need to match
`CSV/Imports/MonthlyUpdateQuestion.csv`. For example, `PATQuestion1`
identifies export columns such as `PATQuestion1_1`, where the suffix
identifies a matrix row. The question descriptions associate the row
with a monitor. The account settings and current USF host requirement
for survey creation are described in
[`vignette("setting-up", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/setting-up.md).

Run the update in the survey month. It copies the tracking workbook to
`CSV/QATimeshift/`, updates the question matrices, and records a
successful update. Survey creation checks that entry before it copies
and publishes the template for the month. The invitation function uses
the survey ID from the creation log. These calls change hosted surveys
and send an invitation, so use a test recipient when trying them in a
Qualtrics sandbox.

``` r

library(CoAirSensor)

survey_date <- Sys.Date()
qualtrics_update_monthly_template_survey()
qualtrics_create_monthly_survey(current_date = survey_date)
qualtrics_send_monthly_survey(current_date = survey_date)
```

## Retrieve the survey responses

After the analyst submits a response, retrieve it using a date in the
original survey month. The function looks for a `SendSurvey` entry in
`CSV/Exports/QualtricsMonthlyLog.csv` and uses the survey ID recorded
during creation, unless you supply one explicitly.

``` r

qualtrics_retrieve_monthly_response(current_date = survey_date)
```

Retrieval saves the latest submission per recipient email and the
question descriptions in separate CSVs under `CSV/Qualtrics/Monthly/`.
If Qualtrics returns an empty export, the existing CSVs remain available
for a later retry.

## Generate the report and send email

The report reads the response CSV, the question descriptions, and the
workbook snapshot for the survey month. It writes a local PDF to
`CSV/Qualtrics/Monthly/Reports/` with the first day of that month in the
filename. The December sample is `DataQAReport - 2026-12-01.pdf`. When
the survey month is current, submitted answers can also update
`CSV/Imports/UnresolvedMonitor.csv`. The bundled PDF template uses
Pandoc and LaTeX.

``` r

qualtrics_generate_monthly_report(
  current_date = survey_date,
  send_email = FALSE
)
```

With SMTP2GO configured, set `send_email = TRUE` to send the PDF to
contacts with the `Maintainer` and `Admin` roles. The function records
`SendReport` after SMTP2GO accepts the message. Once that entry exists,
subsequent report calls for the month skip the report.

The report lists tracking, maintenance, and data follow-up separately.
Several monitors in the excerpt are online and still need maintenance.

![Monthly QA report excerpt with the device and site columns
omitted.](figures/monthly-qa-summary.png)

Monthly QA report excerpt with the device and site columns omitted.

## Inner workings

The monthly log connects the hosted survey to the saved files. The
creation step records the survey ID, and retrieval records the filenames
that the report reads together with the workbook snapshot. This lets an
analyst render a report after the response has arrived.

![The monthly QA workflow updates the template, publishes a survey,
invites the analyst, retrieves the response files, and renders a PDF
with optional email delivery.](figures/workflow-monthly-qa.svg)

The monthly QA workflow updates the template, publishes a survey,
invites the analyst, retrieves the response files, and renders a PDF
with optional email delivery.
