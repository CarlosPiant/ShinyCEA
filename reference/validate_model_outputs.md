# Validate Model Outputs

Runs a model at base case and checks that costs, QALYs, trace, and
survival outputs are internally consistent and plausible.

## Usage

``` r
validate_model_outputs(model, params_df, wtp = 1e+05)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- wtp:

  WTP threshold.

## Value

A data.frame with columns: category, check, status, details.
