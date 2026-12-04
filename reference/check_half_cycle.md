# Check Half-Cycle Correction

Detects whether a model applies half-cycle correction by comparing
outputs with odd vs even cycle counts. Models with HCC produce different
per-cycle payoffs than those without.

## Usage

``` r
check_half_cycle(model, params_df)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

## Value

A data.frame with columns: category, check, status, details.
