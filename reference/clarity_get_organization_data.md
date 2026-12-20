# Get Clarity data for all devices in organization

Retrieves air quality data for all devices within a Clarity
organization. Creates report request, polls for completion, then
downloads the data.

## Usage

``` r
clarity_get_organization_data(
  orgID,
  clarityKey,
  averageTime,
  startT,
  endT,
  fetch_csv_func = clarity_fetch_csv_from_url_through_httr2
)
```

## Arguments

- orgID:

  Character string of the organization ID

- clarityKey:

  Character string containing the Clarity API key

- averageTime:

  Character string specifying aggregation ("day", "hour")

- startT:

  Character string with ISO start timestamp

- endT:

  Character string with ISO end timestamp

- fetch_csv_func:

  Function used to fetch and parse the CSV payload.

## Value

Data frame with organization sensor data. Report or download failures,
empty data, and rows without a `datasourceId` raise an error.

## Details

This is the primary function used by save_clarity_to_csv() to download
data for entire organizations rather than individual sensors, which
reduce API calls. The first URL is downloaded. The console points to the
[Clarity polling
guide](https://api-docs.clarity.io/v2/measurements/report-request-poll.html)
and warns if the report contains additional URLs.
