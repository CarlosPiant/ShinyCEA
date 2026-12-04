# Compare Scenarios Summary

Extracts the optimal strategy (highest NMB) per scenario for a compact
comparison view.

## Usage

``` r
summarize_scenarios(scenario_results)
```

## Arguments

- scenario_results:

  Data.frame from
  [`run_scenarios()`](https://carlospiant.github.io/ShinyCEA/reference/run_scenarios.md).

## Value

A data.frame with one row per scenario: Scenario, Optimal_Strategy,
Cost, QALY, NMB.
