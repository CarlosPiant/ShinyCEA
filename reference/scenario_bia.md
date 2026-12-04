# Run BIA Scenario Comparison

Runs multiple BIA scenarios and compares their budget impacts. Useful
for testing sensitivity to population size, uptake speed, pricing, or
market share assumptions.

## Usage

``` r
scenario_bia(scenarios)
```

## Arguments

- scenarios:

  A named list of BIA configurations. Each element is a list with
  `population`, `shares`, `costs` (or `model` + `params_df`), and
  optionally `uptake`.

## Value

A data.frame with Scenario, Year, Budget_Impact, and Cumulative_Impact
columns.
