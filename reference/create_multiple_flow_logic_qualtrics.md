# Create multiple flow logic expressions

Build a multi-clause BooleanExpression for use in Flow objects.
Conjunctions are inserted between subsequent expressions; the first
clause has no conjunction (NA).

## Usage

``` r
create_multiple_flow_logic_qualtrics(
  logicTypes,
  leftOperands,
  operators,
  rightOperands,
  eqTypes,
  conjunctions
)
```

## Arguments

- logicTypes:

  Character vector of logic types.

- leftOperands:

  Character vector of left operands.

- operators:

  Character vector of operators.

- rightOperands:

  Character vector of right operand values.

- eqTypes:

  Character vector of expression types.

- conjunctions:

  Character vector of conjunctions (e.g. "Or", "And").

## Value

A list matching Qualtrics' BooleanExpression structure.
