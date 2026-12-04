# Plot Health Distribution Across Subgroups

Visualizes how QALYs (or health shortfall) are distributed across
subgroups under each strategy. Includes a Lorenz-curve-style
visualization when ordered by baseline health.

## Usage

``` r
plot_health_distribution(
  dcea_result,
  strategy = NULL,
  show_equal = TRUE,
  palette = NULL
)
```

## Arguments

- dcea_result:

  Output from
  [`run_distributional_cea()`](https://carlospiant.github.io/ShinyCEA/reference/run_distributional_cea.md).

- strategy:

  Strategy to plot (single string).

- show_equal:

  Logical; show the "equal distribution" reference line?

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
