# Create mailing list and add contacts from a personnel list

Uses existing
[`create_mailing_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_mailing_list.md)
and
[`add_mailing_contact()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/add_mailing_contact.md)
helpers to create a mailing list in Qualtrics and add the provided
contacts. This is a thin wrapper and assumes those helper functions
handle API authentication.

## Usage

``` r
create_and_add_contact_from_personnel_list(
  qualtrics_api_key,
  directoryID,
  mailingListName,
  participantList,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  Character. API key or token for Qualtrics access.

- directoryID:

  Character. Qualtrics directory ID where the mailing list will be
  created.

- mailingListName:

  Character. Name for the new mailing list.

- participantList:

  A tibble/data.frame with at least columns `FirstName`, `LastName`, and
  `Email`.

- base_url:

  HTTPS origin for mailing-list and contact requests. Defaults to
  `https://usf.az1.qualtrics.com`.

## Value

The mailing list id returned by
[`create_mailing_list()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_mailing_list.md).

## Details

The function performs a simple deduplication by `Email` before adding
contacts.
