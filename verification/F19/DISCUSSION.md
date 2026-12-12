# F-19 SMTP2GO email requests and responses

## Recipient JSON

SMTP2GO requires the `to` property to be a flat array of address strings. The two email helpers currently produce different JSON shapes. The probe used the real httr2 serializer and captured each request before network I/O. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email), [probe](check_recipient_json.R), and [observed output](recipient-json-baseline.log).

| Helper | One address | Two addresses |
| --- | --- | --- |
| Plain email | Flat array | Nested array |
| Email with attachment | JSON string | Flat array |

Weekly and monthly Qualtrics reports use the attachment helper. The original JSON for a report with a single recipient fell outside SMTP2GO's documented request format. The user approved serializing recipients as a flat array in both helpers and asked for a comment linking to the SMTP2GO documentation. The shared request helper now applies that rule before serialization. [Shared request helper](../../R/Helper_Email.R#L27), [weekly report](../../R/Qualtrics_Weekly_GenerateReport.R#L222), and [monthly report](../../R/Qualtrics_Monthly_GenerateReport.R#L237).

## API processing failures

SMTP2GO documents that HTTP 200 can accompany processing failures. Its response example places the acceptance and failure counts and failure details under `data`. The shared request helper currently returns the parsed body, and the two Qualtrics report workflows ignore it before writing a `SendReport` row. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email), [response example](https://developers.smtp2go.com/docs/send-an-email), and [request helper](../../R/Helper_Email.R#L43).

At `349d8ce`, an offline probe ran both report workflows with fabricated HTTP 200 responses for two recipients. Both workflows logged `SendReport` when both recipients failed and when one succeeded and one failed. The data collectors stopped on a rerun for those periods because they found the `SendReport` entries. The probe wrote actual scratch log files and used synthetic report attachments. [Probe](check_processing_failure.R) and [output](processing-failure-baseline.log).

The user approved raising an error when SMTP2GO reports processing failures and asked for the error check to be documented. The shared request helper now reports the accepted and failed counts and the provider's details. Both report workflows stop before logging `SendReport` for a rejected submission. The API response describes submission acceptance. Final delivery is tracked separately by the provider. [Resolution](RESOLUTION.md#handle-processing-failures-in-http-200-responses) and [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).
