# Plot a One-Way Metamodel Prediction

Plot a One-Way Metamodel Prediction

## Usage

``` r
plot_metamodel(
  mm,
  param = NULL,
  range = NULL,
  nsamp = 100L,
  palette = cea_palette()
)
```

## Arguments

- mm:

  A `cea_metamodel` object.

- param:

  Parameter name to vary (default: first).

- range:

  Optional length-2 numeric range.

- nsamp:

  Number of prediction points.

- palette:

  Color palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot2 object.
