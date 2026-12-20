# Send Email with Attachment via SMTP2GO API

Sends an email with a single file attachment using the SMTP2GO API.
Automatically encodes the file in Base64 and determines MIME type.

## Usage

``` r
send_email_smtp2go_attachment(
  api_key,
  sender,
  recipient,
  subject,
  text_body,
  attachment_path
)
```

## Arguments

- api_key:

  Character string containing SMTP2GO API key

- sender:

  Character string of sender's email address

- recipient:

  Character string of recipient email address

- subject:

  Character string of email subject

- text_body:

  Character string of plain text email body

- attachment_path:

  Character string path to file to attach

## Value

Parsed SMTP2GO response with submission status.

## Details

File is automatically Base64 encoded and MIME type is detected. Only
supports single attachment per email.

An error is raised when SMTP2GO reports recipient-processing errors,
including in an HTTP 200 response. The error includes accepted and
failed counts and any failure details provided by the API. See the
[SMTP2GO send
reference](https://developers.smtp2go.com/reference/send-standard-email).
