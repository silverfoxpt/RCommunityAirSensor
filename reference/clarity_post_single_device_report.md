# Create Clarity API report request for single device

Submits a POST request to the Clarity API v2 to generate a data report
for a specific device within an organization.

## Usage

``` r
clarity_post_single_device_report(
  deviceID,
  organization,
  clarityKey,
  averageTime,
  startT,
  endT
)
```

## Arguments

- deviceID:

  Character string of the device ID to request data for

- organization:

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

List containing the API response with reportId
