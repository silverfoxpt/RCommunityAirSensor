# Record SendReport after successful email submission

Weekly and monthly Qualtrics report functions append `SendReport` from their email branches, after the SMTP2GO response confirms acceptance. A response with a positive `data.succeeded` count confirms submission after the shared helper checks processing failures. A rejected or unconfirmed submission raises an error before the log write. PDF-only runs still produce their reports. The weekly report reads email recipients only for an email run. [User decision](DISCUSSION.md) and [SMTP2GO response example](https://developers.smtp2go.com/docs/send-an-email).

The scratch-log test exercised the default PDF-only run, a later successful email, and a repeat attempt after that success. After PDF-only generation, the real weekly and monthly data collectors reached the response-processing step. Each later accepted submission logged `SendReport` once. Subsequent attempts stopped at the existing duplicate-send guard. [Original output](report-only-baseline.log) and [corrected output](report-only-after.log).

| Check | Result | Evidence |
| --- | --- | --- |
| Existing suite at `3843cfd` | Passed with recorded warnings | [Baseline suite](send-log-baseline-suite.log) |
| New cases on the original source | Exposed PDF-only logging and missing errors for unconfirmed sends | [Baseline regressions](send-log-regression-before.log) |
| Corrected regressions | Both cases passed with 20 assertions | [Focused suite](send-log-regression-after.log) |
| Isolated mutation accepting a zero success count | TC-F20-002 detected the rejected change. The helper was restored byte for byte. | [Mutation check](send-log-mutation.log) |
| Provider rejection and full-acceptance replay | Partial and complete failures preserved both send logs. Full acceptance appended `SendReport` in both cases. | [Offline provider response probe](send-log-rejection-probe.log) |
| Final full suite and package build | Passed after restoring the helper | [Full suite](send-log-suite.log) and [build](send-log-build.log) |

## Select report and download dates

Weekly and monthly Qualtrics reports use the supplied `current_date` to select their log entries, archived responses, question descriptions, metadata snapshot, and output filenames. The default selects today's reporting period. The weekly report uses the snapshot for the calendar month of `current_date`, including when its week crosses a month boundary. Earlier periods require saved inputs. A confirmed `SendReport` entry ends processing before archived inputs are read.

Historical monthly Qualtrics runs read the active unresolved-monitor list without writing to it. That list and the analyst roster are current operational records. Sensor downloads and instant reports select the month preceding their reference date. A completed download log entry ends processing before credentials or monitor files are needed. Instant reports require a saved archive and continue to use live provider status. Monthly analysis defaults to the current month in the selected reporting timezone.

| Check | Evidence |
| --- | --- |
| Original full suite and failing date regressions at `c8f31cf` | [Baseline suite](date-baseline-suite.log), [baseline regressions](date-regression-before.log) |
| Five date workflow regressions and full suite under R 4.4.2 | [Focused run](date-regression-after.log), [full suite](date-suite.log) |
| Detection of a reintroduced current-date snapshot lookup | [Mutation run](date-mutation.log) |
| Regenerated affected help topics and built the source package | [Documentation](date-documentation.log), [build](date-build.log) |

The date regressions use scratch logs and archived CSVs, a real snapshot workbook, and intercepted rendering and provider calls. The tests exercise date routing and the boundaries before external requests. SMTP delivery and live sensor requests were outside this verification run.

## Workbook extent and report rules

The four tracking readers use each worksheet's last populated row and preserve the row-2 headers and column boundaries. TC-F20-009 verifies a real workbook with data on rows 3, 100 and 101, including the host and reference sheets. TC-F20-010 verifies that all four retain the text identifiers in a lone data row at 1101. The shared reader infers column types across the populated range. [Row cap baseline](../review-fixes-before.log), [sparse sheet baseline](workbook-sparse-before.log), and [corrected regressions](../review-fixes-after.log).

The user confirmed that a literal asterisk in the answer marks it abnormal. Appendix B continues to draw random rows on each render. [Approved decisions](../DECISION_LOG.md#approved-f-20-f-04b-and-f-14-decisions) and [original behavior probe](../remaining-findings-probe.log).
