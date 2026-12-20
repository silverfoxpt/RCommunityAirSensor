# Create display logic for a recipient email

Helper that wraps
[`create_display_logic_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_display_logic_qualtrics.md)
to produce an EmbeddedField equality test against `RecipientEmail`. NA
addresses are converted to the placeholder "0" to match Qualtrics'
expectations.

## Usage

``` r
create_email_logic_qualtrics(emailAddress)
```

## Arguments

- emailAddress:

  Character. Email address to match; NA becomes "0".

## Value

A nested list representing the email display logic.
