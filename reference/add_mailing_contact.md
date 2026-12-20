# Add a contact to a Qualtrics mailing list

Add a contact to a Qualtrics mailing list

## Usage

``` r
add_mailing_contact(
  qualtrics_api_key,
  directoryID,
  mailingListID,
  firstname,
  lastname,
  mail,
  base_url = "https://usf.az1.qualtrics.com"
)
```

## Arguments

- qualtrics_api_key:

  API token for Qualtrics.

- directoryID:

  Directory identifier that contains the mailing list.

- mailingListID:

  Mailing list identifier.

- firstname:

  Contact first name.

- lastname:

  Contact last name.

- mail:

  Contact email address.

- base_url:

  Character string for Qualtrics base URL.

## Value

Parsed response invisibly.
