# Build PSA Summary Table

Creates a formatted summary table from PSA results suitable for report
inclusion or display.

## Usage

``` r
build_psa_summary(psa_results, strategies, wtp = 1e+05)
```

## Arguments

- psa_results:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$results.

- strategies:

  Character vector of strategy names.

- wtp:

  WTP threshold.

## Value

A data.frame with Strategy, Cost, QALY, NMB columns (formatted strings).
