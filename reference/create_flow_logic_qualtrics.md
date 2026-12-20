# Create flow logic structure for Qualtrics flow

Same structure as
[`create_display_logic_qualtrics()`](https://silverfoxpt.github.io/RCommunityAirSensor/reference/create_display_logic_qualtrics.md)
but without the `inPage` flag; used when constructing Flow branch logic
objects.

## Usage

``` r
create_flow_logic_qualtrics(
  logicType,
  leftOperand,
  operator,
  rightOperand,
  eqType
)
```

## Arguments

- logicType:

  Character. The logic type.

- leftOperand:

  Character. Left operand name.

- operator:

  Character. Operator name.

- rightOperand:

  Character. Right operand value.

- eqType:

  Character. Expression type.

## Value

A list representing a BooleanExpression for use in Flow objects.
