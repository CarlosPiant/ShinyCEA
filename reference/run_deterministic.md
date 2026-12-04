# Run Deterministic Analysis

Run Deterministic Analysis

## Usage

``` r
run_deterministic(model, params_df, wtp = 1e+05, ref_strategy = NULL)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame (with 'name' and 'base' columns).

- wtp:

  Willingness-to-pay threshold.

- ref_strategy:

  Optional reference strategy. If NULL, auto-selects max NMB.

## Value

A list with results, table, reference, frontier analysis, etc.
