# Send Email via SMTP2GO API

Sends a plain text email using the SMTP2GO API service. Provides
reliable email delivery without SMTP server configuration.

## Usage

``` r
send_email_smtp2go(api_key, sender, recipient, subject, text_body)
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

## Value

Parsed SMTP2GO response with submission status.

## Details

An error is raised when SMTP2GO reports recipient-processing errors,
including in an HTTP 200 response. The error includes accepted and
failed counts and any failure details provided by the API. See the
[SMTP2GO send
reference](https://developers.smtp2go.com/reference/send-standard-email).
