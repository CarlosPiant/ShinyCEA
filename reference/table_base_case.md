# Format Base-Case Results Table

Creates a publication-ready base-case results table from deterministic
analysis output.

## Usage

``` r
table_base_case(det_result, currency_symbol = "$")
```

## Arguments

- det_result:

  Output from
  [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md).

- currency_symbol:

  Currency symbol. Default "\$".

## Value

A data.frame formatted for reporting.
