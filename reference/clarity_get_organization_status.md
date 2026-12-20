# Get Clarity device status summary for organization

Retrieves the current operational status of all devices within a Clarity
organization. Used for monitoring sensor health and connectivity.

## Usage

``` r
clarity_get_organization_status(organization, clarityKey)
```

## Arguments

- organization:

  Character string of the organization ID

- clarityKey:

  Character string containing the Clarity API key

## Value

List containing device status information from the API

## Details

Returns status information including device connectivity, last data
timestamp, and operational health metrics for all sensors in the
organization.
