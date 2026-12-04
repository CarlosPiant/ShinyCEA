# Format PSA Summary Table

Creates a publication-ready PSA summary with mean and 95% credible
intervals for costs, QALYs, and NMB.

## Usage

``` r
table_psa_summary(psa_results, strategies, wtp = 1e+05)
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

A data.frame with Strategy, Cost, QALY, NMB columns (formatted).
