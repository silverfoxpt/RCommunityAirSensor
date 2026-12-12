# F-19 SMTP2GO email requests and responses

## Recipient JSON

SMTP2GO requires the `to` property to be a flat array of address strings. The two email helpers currently produce different JSON shapes. The probe used the real httr2 serializer and captured each request before network I/O. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email), [probe](check_recipient_json.R), and [observed output](recipient-json-baseline.log).

| Helper | One address | Two addresses |
| --- | --- | --- |
| Plain email | Flat array | Nested array |
| Email with attachment | JSON string | Flat array |

Weekly and monthly Qualtrics reports use the attachment helper. The JSON for a report with a single recipient therefore falls outside SMTP2GO's documented request format. The proposed fix is to serialize each address as one element of a flat array in both helpers. [Plain helper](../../R/Helper_Email.R#L73), [attachment helper](../../R/Helper_Email.R#L121), [weekly report](../../R/Qualtrics_Weekly_GenerateReport.R#L222), and [monthly report](../../R/Qualtrics_Monthly_GenerateReport.R#L237).

## API processing failures

SMTP2GO also documents that HTTP 200 can accompany failures listed in the response body. Response handling remains a separate question. [SMTP2GO send reference](https://developers.smtp2go.com/reference/send-standard-email).
