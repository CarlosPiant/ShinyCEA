# Plot Budget Impact Over Time

Plot Budget Impact Over Time

## Usage

``` r
plot_bia(impact_df, palette = NULL)
```

## Arguments

- impact_df:

  Data.frame from run_bia()\$impact with columns Year, Cost_Current,
  Cost_New, Budget_Impact.

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
