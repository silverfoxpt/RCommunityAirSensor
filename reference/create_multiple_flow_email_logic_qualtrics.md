# Create multiple flow email logic expressions

Convert a vector of email addresses into a multi-clause
BooleanExpression where each clause checks `RecipientEmail` equality. NA
addresses are converted to the placeholder "0".

## Usage

``` r
create_multiple_flow_email_logic_qualtrics(emailAddresses)
```

## Arguments

- emailAddresses:

  Character vector of emails.

## Value

A list suitable for use as Flow `BranchLogic` in Qualtrics.
