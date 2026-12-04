# Plot Expected Loss

Plots the expected opportunity loss for each strategy across WTP
thresholds. The optimal strategy at each WTP is the one closest to zero.
Recommended as a complement or alternative to the CEAC (Phelps &
Mushlin, Hunink et al.).

## Usage

``` r
plot_expected_loss(
  el_df,
  palette = NULL,
  show_optimal = FALSE,
  log_scale = FALSE
)
```

## Arguments

- el_df:

  Data.frame from
  [`compute_expected_loss()`](https://carlospiant.github.io/ShinyCEA/reference/compute_expected_loss.md)
  with columns WTP, Strategy, Expected_Loss.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

- show_optimal:

  Logical; mark the strategy with the lowest expected loss at each WTP
  (the optimal strategy; its expected loss is the EVPI).

- log_scale:

  Logical; draw the y-axis on a log10 scale, which magnifies small
  differences between strategies. Zero expected losses cannot be shown
  on a log axis and are dropped from the plot.

## Value

A ggplot object.

## Details

With `show_optimal = TRUE` the lower envelope of the curves is marked
with open squares: it identifies the optimal strategy at each WTP and
its height is the EVPI (Alarid-Escudero et al. 2019, Figure 1B).
