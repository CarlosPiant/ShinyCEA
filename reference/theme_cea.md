# ggplot2 Theme for ShinyCEA Figures

[`ggplot2::theme_minimal()`](https://ggplot2.tidyverse.org/reference/ggtheme.html)
with the ShinyCEA/ShinyModels design: navy titles and axis text, a
transparent background so the cream page shows through on screen
(downloads via
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
stay white unless a background is requested), and the legend at the
bottom.

## Usage

``` r
theme_cea(base_size = 12, legend = "bottom")
```

## Arguments

- base_size:

  Base font size.

- legend:

  Legend position passed to `legend.position`.

## Value

A ggplot2 theme object.

## Examples

``` r
ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point() + theme_cea()
```
