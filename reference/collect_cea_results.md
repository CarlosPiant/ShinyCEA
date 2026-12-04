# Collect All CEA Deterministic Results

Runs deterministic analysis, frontier, tornado, and threshold, and
packages all outputs (tables, plots, metadata) into a single object for
report generation.

## Usage

``` r
collect_cea_results(
  model,
  params_df,
  wtp = 1e+05,
  ref_strategy = NULL,
  tornado_target = NULL,
  threshold_param = NULL
)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- wtp:

  WTP threshold.

- ref_strategy:

  Optional reference strategy.

- tornado_target:

  Target strategy for tornado (auto-selected if NULL).

- threshold_param:

  Parameter for threshold analysis (first tornado param if NULL).

## Value

A list with `$det` (deterministic result), `$plots` (named ggplot list),
`$tables` (named data.frame list).
