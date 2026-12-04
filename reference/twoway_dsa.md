# Two-Way Deterministic Sensitivity Analysis

Varies two parameters simultaneously over a grid and computes the
outcome metric (INB or ICER) at each combination. Produces data suitable
for heatmap visualization with an optional contour showing the decision
boundary (where the optimal strategy switches).

## Usage

``` r
twoway_dsa(
  model,
  base_pars,
  param1,
  param2,
  range1,
  range2,
  n_grid = 25L,
  ref,
  target,
  wtp = 1e+05,
  metric = c("INB", "ICER")
)
```

## Arguments

- model:

  A `cea_model` object.

- base_pars:

  Named list of base-case parameter values.

- param1:

  Name of the first parameter.

- param2:

  Name of the second parameter.

- range1:

  Numeric vector of length 2: min and max for param1.

- range2:

  Numeric vector of length 2: min and max for param2.

- n_grid:

  Number of grid points per dimension (default 25).

- ref:

  Reference strategy.

- target:

  Target strategy.

- wtp:

  WTP threshold.

- metric:

  One of "INB" or "ICER".

## Value

A list with:

- grid:

  Data.frame with param1, param2, and metric columns

- param1:

  Name of first parameter

- param2:

  Name of second parameter

- ref:

  Reference strategy

- target:

  Target strategy

- metric:

  Metric used
