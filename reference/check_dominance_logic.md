# Check Dominance Logic

Validates the frontier analysis: correctly identified dominated and
extendedly dominated strategies, monotone sequential ICERs, and
consistency between NMB ranking and ICER ordering.

## Usage

``` r
check_dominance_logic(det_result, wtp = 1e+05)
```

## Arguments

- det_result:

  Output from
  [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md).

- wtp:

  WTP threshold used in the analysis.

## Value

A data.frame with columns: category, check, status, details.
