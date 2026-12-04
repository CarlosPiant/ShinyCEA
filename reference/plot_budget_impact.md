# Plot Budget Impact with Cost Decomposition

Enhanced BIA plot showing annual budget impact with optional cost
component breakdown.

## Usage

``` r
plot_budget_impact(bia_result, show_components = FALSE, palette = NULL)
```

## Arguments

- bia_result:

  Output from
  [`run_bia_modern()`](https://carlospiant.github.io/ShinyCEA/reference/run_bia_modern.md).

- show_components:

  Logical; show cost component breakdown? Only available when cost
  components were provided via
  [`define_cost_components()`](https://carlospiant.github.io/ShinyCEA/reference/define_cost_components.md).

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
