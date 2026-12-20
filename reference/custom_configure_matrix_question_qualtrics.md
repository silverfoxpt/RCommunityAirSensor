# Configure a matrix question for Qualtrics

Populate the `questionConfig` object with `Choices`, `ChoiceOrder`, and
optionally `Answers`/`AnswerOrder`. Display logic for individual choices
can be attached when provided.

## Usage

``` r
custom_configure_matrix_question_qualtrics(
  questionConfig,
  choices,
  choicesDisplayLogics,
  answers,
  questionText = NA,
  changeAnswer = TRUE
)
```

## Arguments

- questionConfig:

  List. Existing question configuration object returned by the Qualtrics
  API.

- choices:

  Character or list. Display texts for each choice.

- choicesDisplayLogics:

  List of display logic objects corresponding to each choice. Use
  [`list()`](https://rdrr.io/r/base/list.html) for no display logic.

- answers:

  Character or list. Answer display texts.

- questionText:

  Character or NA. Optional question text to set.

- changeAnswer:

  Logical. If TRUE, `Answers` and `AnswerOrder` are set.

## Value

The modified `questionConfig` list.
