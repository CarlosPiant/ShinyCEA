# Compute Expected Value of Perfect Information (EVPI)

Calculates EVPI across a grid of WTP thresholds from PSA results. EVPI
equals the expected maximum NMB with perfect information minus the
maximum expected NMB with current information.

## Usage

``` r
compute_evpi(psa_results, strategies, wtp_max = 2e+05, wtp_step = 2000)
```

## Arguments

- psa_results:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$results.

- strategies:

  Character vector of strategy names.

- wtp_max:

  Maximum WTP for the grid.

- wtp_step:

  Step size for the WTP grid.

## Value

A data.frame with columns WTP and EVPI.
