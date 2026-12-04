# Plot NMB by Subgroup

Grouped bar chart showing NMB per subgroup per strategy.

## Usage

``` r
plot_nmb_by_subgroup(
  dcea_result,
  metric = c("NMB", "QALY", "Cost"),
  palette = NULL
)
```

## Arguments

- dcea_result:

  Output from
  [`run_distributional_cea()`](https://carlospiant.github.io/ShinyCEA/reference/run_distributional_cea.md).

- metric:

  One of "NMB", "QALY", or "Cost".

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
