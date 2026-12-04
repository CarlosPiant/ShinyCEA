# Validate Parameters and Model (Health Checks)

Validate Parameters and Model (Health Checks)

## Usage

``` r
validate_params_and_model(model, df, wtp = 1e+05)
```

## Arguments

- model:

  A `cea_model` object.

- df:

  Parameter data.frame.

- wtp:

  WTP threshold.

## Value

A data.frame with columns: check, status, details, fix_hint.
