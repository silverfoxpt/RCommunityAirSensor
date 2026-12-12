# F-20 Report workflow behavior

## PDF-only runs record SendReport

The weekly and monthly Qualtrics report functions default to `send_email = FALSE`. Both write `SendReport` after rendering, including when they skip sending. Their data collectors use that action to skip a repeat run for the same period. [Weekly report](../../R/Qualtrics_Weekly_GenerateReport.R#L219) and [monthly report](../../R/Qualtrics_Monthly_GenerateReport.R#L234).

At `3843cfd`, a synthetic check exercised the two default calls with scratch CSV logs, a render stub, and an intercepted email helper. The default calls produced two report files and made zero email calls. Both logs gained `SendReport`. A second run for the same periods used the real data collectors with email enabled. Both returned before rendering or sending. [Probe](check_report_only_log.R) and [output](report-only-baseline.log).

The user approved writing `SendReport` only after an email submission succeeds and requested an error otherwise. Both report workflows now require positive acceptance from SMTP2GO before writing the action. A PDF-only run leaves the period available for a later email run. [Resolution](RESOLUTION.md) and [SMTP2GO response example](https://developers.smtp2go.com/docs/send-an-email).
