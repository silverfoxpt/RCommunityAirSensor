# Create display logic structure for Qualtrics

Creates a nested list structure representing a single display logic
expression used by the Qualtrics API. This is a lightweight helper used
when constructing question display logic or flow branch conditions.

## Usage

``` r
create_display_logic_qualtrics(
  logicType,
  leftOperand,
  operator,
  rightOperand,
  eqType
)
```

## Arguments

- logicType:

  Character. The logic type (e.g. "EmbeddedField").

- leftOperand:

  Character. Left operand name used in the expression.

- operator:

  Character. Comparison operator (e.g. "EqualTo").

- rightOperand:

  Character. Right-hand value to compare against.

- eqType:

  Character. Expression type (commonly "Expression").

## Value

A nested list representing Qualtrics display logic.

## Details

The returned list follows the Qualtrics API structure for a
BooleanExpression with a single If clause.
