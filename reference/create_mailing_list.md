# Create a mailing list in a Qualtrics directory

Create a mailing list in a Qualtrics directory

## Usage

``` r
create_mailing_list(
  qualtrics_api_key,
  directoryID,
  listName,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- directoryID:

  Directory identifier.

- listName:

  Desired mailing list name.

- base_url:

  Character string for Qualtrics base URL.

## Value

The newly created mailing list id as a character string.
