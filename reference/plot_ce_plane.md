# Cost-Effectiveness Plane Plot

Cost-Effectiveness Plane Plot

## Usage

``` r
plot_ce_plane(inc_df, wtp, palette = NULL)
```

## Arguments

- inc_df:

  Data.frame with columns: strategy, inc_qaly, inc_cost.

- wtp:

  WTP threshold for the diagonal line.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
