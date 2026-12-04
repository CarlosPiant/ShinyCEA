# Collect All PSA Results

Runs PSA, CEAC, expected loss, and EVPI/EVPPI, and packages all outputs.

## Usage

``` r
collect_psa_results(model, params_df, det_result, wtp = 1e+05, n_psa = 1000L)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- det_result:

  Output from
  [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md)
  (needed for reference strategy).

- wtp:

  WTP threshold.

- n_psa:

  Number of PSA iterations.

## Value

A list with `$psa`, `$plots`, `$tables`.
