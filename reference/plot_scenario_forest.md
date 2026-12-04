# Scenario Comparison Forest Plot

Displays the ICER (or NMB) of a target strategy vs. reference across
scenarios as a forest-plot-style dot-and-line chart. Each row is a
scenario; a vertical reference line marks the WTP threshold (for ICER)
or zero (for NMB).

## Usage

``` r
plot_scenario_forest(
  scenario_results,
  target,
  metric = c("ICER", "NMB"),
  wtp = 1e+05,
  palette = NULL
)
```

## Arguments

- scenario_results:

  Data.frame from
  [`run_scenarios()`](https://carlospiant.github.io/ShinyCEA/reference/run_scenarios.md).

- target:

  Target strategy to compare vs. reference.

- metric:

  One of "ICER" or "NMB".

- wtp:

  WTP threshold (used for the reference line in ICER mode).

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
