# Create flow logic for recipient email

Similar to
[`create_email_logic_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_email_logic_qualtrics.md)
but returns the Flow-style BooleanExpression used in Flow objects.

## Usage

``` r
create_flow_email_logic_qualtrics(emailAddress)
```

## Arguments

- emailAddress:

  Character. Email address; NA becomes "0".

## Value

A nested list for Flow branch logic.
