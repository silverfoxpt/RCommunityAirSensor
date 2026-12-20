# Build a multiple-choice question body for the Qualtrics API

Helper that assembles the JSON-like list structure for a multiple-choice
question payload.

## Usage

``` r
create_multiple_choice_body(
  questionOptions,
  questionText,
  allowMultipleChoice = FALSE
)
```

## Arguments

- questionOptions:

  Character vector of choice labels.

- questionText:

  Character string with the question prompt.

- allowMultipleChoice:

  Logical; if TRUE uses multiple-answer selector.

## Value

A list suitable for
[`httr2::req_body_json()`](https://httr2.r-lib.org/reference/req_body.html)
when creating a question.
