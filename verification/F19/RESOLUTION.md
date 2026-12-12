# Send flat SMTP2GO recipient arrays

The shared request builder turns the recipients into an unnamed list before httr2 serializes the payload. Both email helpers therefore send a flat JSON array for one or more addresses. The normalization comment links to the provider's request contract. [Implementation](../../R/Helper_Email.R#L27) and [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).

The before-and-after probe runs both actual email helpers and captures the JSON while intercepting the request at the HTTP boundary. The one-address attachment request and two-address plain request now use the same array format. The regression also covers a named R character vector. [Original JSON](recipient-json-baseline.log), [corrected JSON](recipient-json-after.log), and [regression](../../tests/testthat/test-Helper_Email.R).

| Check | Result | Evidence |
| --- | --- | --- |
| Baseline suite at `f39e3cf` | Passed with recorded warnings | [Baseline suite](baseline-suite.log) |
| New regression at baseline | Exposed scalar and nested serialization | [Before](recipient-regression-before.log) |
| Focused corrected suite | All 19 assertions passed | [After](recipient-regression-after.log) |
| Isolated normalization mutation | TC-F19-001 detected the original shapes. The scratch source was restored. | [Mutation check](recipient-mutation.log) |
| Final full suite | Passed with recorded warnings | [Full suite](after-suite.log) |
| Package build | Passed from the restored scratch source | [Build](recipient-build.log) |

## Handle processing failures in HTTP 200 responses

Both email helpers use the shared response check. A positive `data.failed` count or nonempty `data.failures` produces an error with the available accepted and failed counts and the provider's details. A successful submission returns the parsed response. The public help for both helpers documents the failure check. [Implementation](../../R/Helper_Email.R#L43), [plain email help](../../man/send_email_smtp2go.Rd), and [attachment help](../../man/send_email_smtp2go_attachment.Rd).

The scratch-log probe showed that weekly and monthly reports originally appended `SendReport` for both partial and complete rejection. Both now stop before appending that action on rejection. The full-acceptance control appends `SendReport` in both workflows. [Original output](processing-failure-baseline.log) and [corrected output](processing-failure-after.log).

| Check | Result | Evidence |
| --- | --- | --- |
| Baseline suite at `349d8ce` | Passed with existing warnings | [Baseline suite](processing-baseline-suite.log) |
| New failure cases at baseline | The test exposed three missing errors | [Before](processing-regression-before.log) |
| Focused corrected suite | All 23 assertions passed | [After](processing-regression-after.log) |
| Count-only and details-only mutations | The regression detected removing either signal. The source was restored byte for byte. | [Count mutation](M-F19-002.log) and [details mutation](M-F19-003.log) |
| Public help and package build | Both help topics passed `checkRd()`, and the package built successfully | [Help check](processing-check-rd.log) and [build](processing-build.log) |
| Final full suite | Passed with existing warnings | [Full suite](processing-after-suite.log) |
