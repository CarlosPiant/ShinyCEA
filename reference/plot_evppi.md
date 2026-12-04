# Plot EVPPI Bar Chart

Plot EVPPI Bar Chart

## Usage

``` r
plot_evppi(evppi_df, top_n = 15, palette = NULL)
```

## Arguments

- evppi_df:

  Data.frame from
  [`compute_evppi()`](https://carlospiant.github.io/ShinyCEA/reference/compute_evppi.md)
  with columns Parameter and EVPPI.

- top_n:

  Show only the top N parameters. Default 15.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
