# Plot EVPI Across WTP Thresholds

Plot EVPI Across WTP Thresholds

## Usage

``` r
plot_evpi(evpi_df, palette = NULL)
```

## Arguments

- evpi_df:

  Data.frame from
  [`compute_evpi()`](https://carlospiant.github.io/ShinyCEA/reference/compute_evpi.md)
  with columns WTP and EVPI.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
