# Plot Weighted Comparator Results

Bar chart comparing cost and QALY across composites, with strategy
composition shown as stacked segments.

## Usage

``` r
plot_weighted_comparison(detail_df, metric = c("Cost", "QALY"), palette = NULL)
```

## Arguments

- detail_df:

  Data.frame from
  [`run_weighted_analysis()`](https://carlospiant.github.io/ShinyCEA/reference/run_weighted_analysis.md)\$details.

- metric:

  One of "Cost" or "QALY".

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
