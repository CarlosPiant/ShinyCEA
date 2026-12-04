# Compute Expected Loss by Strategy

For each strategy at each WTP, the expected loss is the difference
between that strategy's expected NMB and the maximum expected NMB across
strategies with perfect information. The optimal strategy at a given WTP
is the one with the lowest expected loss. Unlike CEAC, expected loss
reflects the magnitude of the wrong decision, not just its probability.

## Usage

``` r
compute_expected_loss(
  psa_results,
  strategies,
  wtp_max = 2e+05,
  wtp_step = 2000
)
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

A data.frame with columns WTP, Strategy, and Expected_Loss.
