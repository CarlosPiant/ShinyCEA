# Check Discounting Consistency

Verifies that discounting is correctly implemented by comparing results
with and without discounting, and checking that discount rate parameters
are in a reasonable range.

## Usage

``` r
check_discounting(model, params_df, wtp = 1e+05)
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
