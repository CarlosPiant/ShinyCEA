# Check PSA Input Validity

Validates that PSA-eligible parameters have appropriate distributions,
domain-consistent bounds, and reasonable uncertainty ranges.

## Usage

``` r
check_psa_inputs(param_df)
```

## Arguments

- param_df:

  Parameter data.frame.

## Value

A data.frame with columns: category, check, status, details.
