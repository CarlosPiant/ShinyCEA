# CEAC Plot

Plots the cost-effectiveness acceptability curve of each strategy. When
`ceaf` is supplied, the cost-effectiveness acceptability frontier is
superimposed as open squares on the curve of the optimal strategy at
each WTP, as in Figure 1A of Alarid-Escudero et al. (2019).

## Usage

``` r
plot_ceac(ceac_long, palette = NULL, ceaf = NULL)
```

## Arguments

- ceac_long:

  Data.frame with columns: WTP, Strategy, ProbCE.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

- ceaf:

  Optional data.frame from
  [`compute_ceaf()`](https://carlospiant.github.io/ShinyCEA/reference/compute_ceaf.md)
  (columns WTP, Strategy, ProbCE) to superimpose the frontier. Compute
  it on the same WTP grid as the CEAC so the markers sit on the curves.

## Value

A ggplot object.
