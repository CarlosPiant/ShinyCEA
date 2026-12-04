# Format Incremental Results Table

Creates a publication-ready incremental comparison table showing each
strategy versus the reference.

## Usage

``` r
table_incremental(det_result, currency_symbol = "$")
```

## Arguments

- det_result:

  Output from
  [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md).

- currency_symbol:

  Currency symbol. Default "\$".

## Value

A data.frame formatted for reporting.
