# Cost-Effectiveness Frontier Plot

Cost-Effectiveness Frontier Plot

## Usage

``` r
plot_frontier(
  classified_df,
  title = "Cost-Effectiveness Frontier",
  palette = NULL
)
```

## Arguments

- classified_df:

  Data.frame with columns: Strategy, Cost, QALY, Status.

- title:

  Plot title.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
