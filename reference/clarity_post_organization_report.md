# Create Clarity API report request for all organization devices

Submits a POST request to get data for all devices within an
organization. Uses allDatasources=TRUE to retrieve data from all sensors
in the org.

## Usage

``` r
clarity_post_organization_report(
  organization,
  clarityKey,
  averageTime,
  startT,
  endT
)
```

## Arguments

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
