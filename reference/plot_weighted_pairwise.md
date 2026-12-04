# Plot Pairwise ICER/INB for Weighted Composites

Plot Pairwise ICER/INB for Weighted Composites

## Usage

``` r
plot_weighted_pairwise(
  pairwise_df,
  metric = c("ICER", "INB"),
  wtp = 1e+05,
  palette = NULL
)
```

## Arguments

- pairwise_df:

  Data.frame from
  [`run_weighted_analysis()`](https://carlospiant.github.io/ShinyCEA/reference/run_weighted_analysis.md)\$pairwise.

- metric:

  One of "ICER" or "INB".

- wtp:

  WTP threshold.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
