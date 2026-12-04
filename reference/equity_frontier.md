# Plot Equity-Efficiency Frontier

Plots strategies on a plane where x = total population NMB (efficiency)
and y = equity metric (e.g., equity-weighted NMB or negative
concentration index). Strategies in the northeast are both efficient and
equitable.

## Usage

``` r
equity_frontier(
  dcea_result,
  epsilon_values = c(0, 0.5, 1, 2, 5),
  palette = NULL
)
```

## Arguments

- dcea_result:

  Output from
  [`run_distributional_cea()`](https://carlospiant.github.io/ShinyCEA/reference/run_distributional_cea.md).

- epsilon_values:

  Numeric vector of inequality aversion values to plot for the Atkinson
  frontier. Default c(0, 0.5, 1, 2, 5).

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
