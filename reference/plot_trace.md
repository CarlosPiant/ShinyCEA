# Markov Trace Plot

Markov Trace Plot

## Usage

``` r
plot_trace(trace_df, state_filter = NULL, facet = TRUE, palette = NULL)
```

## Arguments

- trace_df:

  Data.frame with columns: strategy, time, state, prob.

- state_filter:

  Optional; show only this state (across strategies).

- facet:

  Logical; facet by strategy?

- palette:

  Optional palette from
  [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md).

## Value

A ggplot object.
