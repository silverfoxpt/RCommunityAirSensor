# Validate and apply the incomplete-download mode

`validate_automatic_download()` checks the mode before requests are
sent. `accept_partial_download()` applies a validated mode after
requests finish.

## Usage

``` r
validate_automatic_download(mode)

accept_partial_download(mode, manual_confirmation)
```

## Arguments

- mode:

  One case-sensitive string, either `"AUTO_ACCEPT"`, `"AUTO_REJECT"`, or
  `"MANUAL"`.

- manual_confirmation:

  Logical expression evaluated only in manual mode. The download
  workflow supplies the user's decision in interactive R or `FALSE` in a
  non-interactive session.

## Value

Validation returns invisibly on success and errors on invalid input. The
decision helper returns `TRUE` for automatic acceptance, `FALSE` for
automatic rejection, or the value of `manual_confirmation`.
