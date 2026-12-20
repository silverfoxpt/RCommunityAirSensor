# Check that SMTP2GO confirmed acceptance

Checks the parsed reply from a successful send request before a report
workflow records a send in its log.

## Usage

``` r
require_smtp2go_acceptance(response)
```

## Arguments

- response:

  Parsed SMTP2GO response returned by
  [`send_email_smtp2go()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/send_email_smtp2go.md)
  or
  [`send_email_smtp2go_attachment()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/send_email_smtp2go_attachment.md).

## Value

Invisibly returns `NULL` when `data$succeeded` is a finite positive
number. Raises an error when acceptance could not be confirmed.
