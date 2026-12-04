# Subgroup Forest Plot

Displays ICERs or INBs across subgroups as a forest-plot-style chart.
Each row is a subgroup; a vertical reference line marks the WTP
threshold (for ICER) or zero (for INB). Color indicates
cost-effectiveness.

## Usage

``` r
plot_subgroup_forest(
  subgroup_results,
  metric = c("ICER", "INB"),
  wtp = 1e+05,
  palette = NULL
)
```

## Arguments

- subgroup_results:

  Data.frame from
  [`run_subgroups()`](https://carlospiant.github.io/ShinyCEA/reference/run_subgroups.md).

- metric:

  One of "ICER" or "INB".

- wtp:

  WTP threshold.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
