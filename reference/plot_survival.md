# Survival Plot

Survival Plot

## Usage

``` r
plot_survival(
  surv_df,
  curve_name = "OS",
  envelope_df = NULL,
  facet = FALSE,
  palette = NULL
)
```

## Arguments

- surv_df:

  Data.frame with columns: time, surv, strategy, curve.

- curve_name:

  Which curve to plot (e.g. "OS", "PFS").

- envelope_df:

  Optional PSA envelope data.frame with: time, strategy, median, lower,
  upper, curve.

- facet:

  Logical; facet by strategy?

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
