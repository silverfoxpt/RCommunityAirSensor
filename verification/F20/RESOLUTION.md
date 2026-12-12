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
