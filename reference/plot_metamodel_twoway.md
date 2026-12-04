# Plot a Two-Way Metamodel Prediction (Contour/Heatmap)

Plot a Two-Way Metamodel Prediction (Contour/Heatmap)

## Usage

``` r
plot_metamodel_twoway(
  mm,
  params,
  strategy,
  nsamp = 50L,
  palette = cea_palette()
)
```

## Arguments

- mm:

  A `cea_metamodel` object.

- params:

  Character vector of length 2.

- strategy:

  Which strategy to plot.

- nsamp:

  Grid resolution per axis.

- palette:

  Color palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot2 object.
