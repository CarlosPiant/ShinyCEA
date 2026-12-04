# Tornado Plot (Color by Bound)

Tornado Plot (Color by Bound)

## Usage

``` r
plot_tornado(tor_df, base_val, metric_label, title = NULL, palette = NULL)
```

## Arguments

- tor_df:

  Data.frame from build_tornado_data() with columns: name, bound, value,
  base.

- base_val:

  Scalar base-case metric value.

- metric_label:

  Label for x-axis.

- title:

  Plot title.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).
  Defaults to classic.

## Value

A ggplot object or NULL if data is insufficient.
