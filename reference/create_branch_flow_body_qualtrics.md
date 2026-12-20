# Create a Qualtrics Branch flow body

Construct a list representing a Qualtrics Flow Branch element.

## Usage

``` r
create_branch_flow_body_qualtrics(description, flowID, logic, subflow = list())
```

## Arguments

- description:

  Character. Branch description text.

- flowID:

  Character or numeric. Flow identifier.

- logic:

  List. Branch logic structure (from flow logic helpers).

- subflow:

  List. Optional nested flow elements.

## Value

A list representing a Flow `Branch` element.
