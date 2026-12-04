# Threshold Analysis Plot

Threshold Analysis Plot

## Usage

``` r
plot_threshold(
  grid_df,
  threshold,
  param_name,
  wtp,
  mode = c("icer", "inb"),
  palette = NULL
)
```

## Arguments

- grid_df:

  Data.frame from threshold_analysis()\$grid.

- threshold:

  Numeric threshold value (may be NA).

- param_name:

  Parameter name for x-axis label.

- wtp:

  WTP value.

- mode:

  "icer" or "inb".

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
