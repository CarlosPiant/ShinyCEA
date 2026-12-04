# Check Scenario Robustness

Evaluates whether the optimal strategy is consistent across a set of
scenarios. Flags when a substantial fraction of scenarios change the
conclusion.

## Usage

``` r
check_scenario_robustness(
  model,
  params_df,
  scenarios,
  wtp = 1e+05,
  threshold = 0.7
)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- scenarios:

  Named list of scenarios (parameter overrides).

- wtp:

  WTP threshold.

- threshold:

  Fraction of scenarios that must agree for "robust" (default 0.70 =
  70%).

## Value

A data.frame with columns: category, check, status, details.
