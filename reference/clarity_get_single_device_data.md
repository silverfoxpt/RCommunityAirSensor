# Get Clarity data for single device

Retrieves air quality data for a specific Clarity device by creating a
report request and polling until completion, then downloading the CSV
data.

## Usage

``` r
clarity_get_single_device_data(
  deviceID,
  orgID,
  clarityKey,
  averageTime,
  startT,
  endT
)
```

## Arguments

- deviceID:

  Character string of the device ID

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

## Value

Data frame with sensor measurements. Report or download failures, empty
data, and rows without a `datasourceId` raise an error.

## Details

The first URL is downloaded. The console points to the [Clarity polling
guide](https://api-docs.clarity.io/v2/measurements/report-request-poll.html)
and warns if the report contains additional URLs.
