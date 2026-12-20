# Distribute a Qualtrics survey via mailing list

Schedule a distribution using mailing lists, message/library references
and a survey link. Links expire one calendar month from the current UTC
time. If the next month lacks that day, the link expires on its last day
at the same UTC time. The `base_url` parameter allows using different
data centers.

## Usage

``` r
distribute_qualtrics_survey(
  qualtrics_api_key,
  libraryID,
  messageID,
  mailingID,
  qualtricsEmailSubject,
  surveyID,
  isMultiple = FALSE,
  from_name = "Qualtrics",
  from_email = "noreply@qualtrics.com",
  reply_to_email = "noreply@qualtrics.com",
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- libraryID:

  Library identifier for the message template.

- messageID:

  Message identifier inside the library.

- mailingID:

  Mailing list identifier to receive the distribution.

- qualtricsEmailSubject:

  Email subject base text.

- surveyID:

  Survey identifier to distribute.

- isMultiple:

  Logical indicating whether distribution is "Multiple" or "Individual".

- from_name:

  Sender display name (defaults to "Qualtrics").

- from_email:

  Sender email address used in the header.

- reply_to_email:

  Reply-to address used in the header.

- base_url:

  HTTPS origin for the Qualtrics datacenter, such as
  `https://usf.az1.qualtrics.com` (the default).

## Value

Parsed JSON response from the distribution request.
