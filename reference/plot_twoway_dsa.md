# Plot Two-Way DSA Heatmap

Renders a filled contour (heatmap) of the two-way DSA grid. For INB, a
contour line at INB = 0 marks the decision boundary. For ICER, the
contour is at ICER = WTP.

## Usage

``` r
plot_twoway_dsa(twoway_result, show_contour = TRUE, palette = NULL)
```

## Arguments

- twoway_result:

  Output from
  [`twoway_dsa()`](https://carlospiant.github.io/ShinyCEA/reference/twoway_dsa.md).

- show_contour:

  Logical; show the decision boundary contour?

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
