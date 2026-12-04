# Check Proportional Hazards Assumption

Tests whether treatment-arm survival curves cross the comparator curve,
which would violate the proportional hazards assumption commonly used in
partitioned survival models.

## Usage

``` r
check_ph_assumption(model, params_df, ref = NULL)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- ref:

  Reference strategy to compare against.

## Value

A data.frame with columns: category, check, status, details.
