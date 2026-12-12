# F-20 Report workflow behavior

## PDF-only runs record SendReport

The weekly and monthly Qualtrics report functions default to `send_email = FALSE`. Both write `SendReport` after rendering, including when they skip sending. Their data collectors use that action to skip a repeat run for the same period. [Weekly report](../../R/Qualtrics_Weekly_GenerateReport.R#L219) and [monthly report](../../R/Qualtrics_Monthly_GenerateReport.R#L234).

At `3843cfd`, a synthetic check exercised the two default calls with scratch CSV logs, a render stub, and an intercepted email helper. The default calls produced two report files and made zero email calls. Both logs gained `SendReport`. A second run for the same periods used the real data collectors with email enabled. Both returned before rendering or sending. [Probe](check_report_only_log.R) and [output](report-only-baseline.log).

The user approved writing `SendReport` only after an email submission succeeds and requested an error otherwise. Both report workflows now require positive acceptance from SMTP2GO before writing the action. A PDF-only run leaves the period available for a later email run. [Resolution](RESOLUTION.md) and [SMTP2GO response example](https://developers.smtp2go.com/docs/send-an-email).

## Monthly Qualtrics reports use the current month

The monthly report function and its data collector derive the reporting month from `Sys.Date()`. The collector relies on the same default when reading the monitor snapshot. Monthly survey creation and response retrieval already accept `current_date`. [Monthly report and collector](../../R/Qualtrics_Monthly_GenerateReport.R#L28), [snapshot reader](../../R/Qualtrics_Helper_Secondary.R#L518), and [response retrieval](../../R/Qualtrics_Monthly_RetrieveSurvey.R#L59).

At `c8f31cf`, scratch files contained April 2026 responses, log entries, and a readable April monitor snapshot. The monthly report returned without rendering because it looked for records for the current month. Passing `current_date` produced an unused-argument error. The snapshot reader could load the April workbook when called with its date. [Probe](check_monthly_report_date.R) and [output](monthly-date-baseline.log).

A proposed correction is to give the report and collector a `current_date` argument that defaults to today. The selected month would drive response and snapshot selection, the report label and filename, and the send log. The report currently writes to the active `UnresolvedMonitor.csv` after rendering, so historical runs need an explicit decision about whether to update that list. [Current report write](../../R/Qualtrics_Monthly_GenerateReport.R#L227).

The user approved a selectable date with current-period defaults, errors for future dates, and checks for saved inputs or prior completion before processing historical periods. Historical monthly reports leave the active unresolved-monitor list read-only.
