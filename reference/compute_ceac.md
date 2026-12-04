# Compute CEAC from PSA Results

Compute CEAC from PSA Results

## Usage

``` r
compute_ceac(psa_results, strategies, wtp_max = 2e+05, wtp_step = 5000)
```

## Arguments

- psa_results:

  Data.frame from run_psa()\$results.

- strategies:

  Character vector of strategy names.

- wtp_max:

  Maximum WTP for the grid.

- wtp_step:

  Step size for WTP grid.

## Value

A data.frame in long format with columns WTP, Strategy, ProbCE.
