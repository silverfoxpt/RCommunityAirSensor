# Weekly community surveys

## Introduction

The weekly survey asks site hosts to check the monitors at their sites.
The report shows who submitted a response and summarizes observations
such as whether a monitor is online, collecting data, or connected to
Wi-Fi. Site short codes connect hosts to monitors, and recipient email
connects each submission to the person invited.

## Update the template, create, and send the survey

The workflow uses the hosted weekly template, its question mapping in
`CSV/Imports/WeeklyUpdateQuestion.csv`, and a dated workbook snapshot in
`CSV/QATimeshift/`. The snapshot contains the monitor list and the
`SitesAndHosts` sheet used to prepare the recipient list. The weekly
template update reuses the current month’s snapshot if it exists. If the
snapshot is missing, the update copies `CAMNMonitorTracking.xlsx` from
`RECORDS_ROOT_FOLDER`. The account settings and current USF host
requirement for survey creation are described in
[`vignette("setting-up", package = "CoAirSensor")`](https://silverfoxpt.github.io/RCommunityAirSensor/articles/setting-up.md).

The template update populates the configured Clarity and PurpleAir
questions. The next two calls publish a survey for the week and send the
invitations. Keep the same date when retrieving responses and rendering
the report so the week and workbook month remain consistent.

``` r

library(CoAirSensor)

survey_date <- Sys.Date()
qualtrics_update_weekly_template_survey()
qualtrics_create_weekly_survey(current_date = survey_date)
qualtrics_send_weekly_survey(current_date = survey_date)
```

## Retrieve the survey responses

Retrieve after at least one host has responded. The retrieval function
uses the survey ID from the creation log once a `SendSurvey` entry
exists for the week. It saves the latest submission per recipient email
and the question descriptions under `CSV/Qualtrics/Weekly/`. An empty
export leaves the saved CSV files available for a later retry.

``` r

qualtrics_retrieve_weekly_response(current_date = survey_date)
```

During the active cycle,
[`qualtrics_send_reminder_email()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/qualtrics_send_reminder_email.md)
uses the saved responses to identify site hosts who have yet to respond.
The reminder is separate from the report email.

## Generate the report and send email

The report reads both saved CSVs and the workbook snapshot. It writes
`WeeklyCommunitySensorReport - YYYY-MM-DD.pdf` under
`CSV/Qualtrics/Weekly/Reports/`, where the date is the start of the
survey week. In the sample, this date is May 17, 2026. The bundled PDF
template uses Pandoc and LaTeX.

``` r

qualtrics_generate_weekly_report(
  current_date = survey_date,
  send_email = FALSE
)
```

Set `send_email = TRUE` to submit the PDF through SMTP2GO to the
`Maintainer` and `Admin` contacts in `CSV/Imports/MainPersonnel.csv`. A
successful submission adds a `SendReport` entry to
`CSV/Exports/QualtricsWeeklyLog.csv`. Subsequent report calls for the
week skip the report once that entry exists.

The Submitted column shows which host responses the report matched to
the roster. Sensor conditions appear in a separate section of the
report.

![Weekly report submission status with contact, site, and monitor
details covered.](figures/weekly-qa-submission-status.png)

Weekly report submission status with contact, site, and monitor details
covered.

## Inner workings

The workbook snapshot supplies the contacts and monitor site codes for
the weekly workflow. The weekly log connects the published survey to the
response and question-description files used by the report. Saved
responses also let the reminder function identify contacts who have yet
to respond.

![The weekly workflow updates the template, publishes a survey, invites
site contacts from the workbook snapshot, and uses saved responses for
reminders and the report.](figures/workflow-weekly-survey.svg)

The weekly workflow updates the template, publishes a survey, invites
site contacts from the workbook snapshot, and uses saved responses for
reminders and the report.
