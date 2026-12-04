# Check PSA Convergence

Evaluates whether the PSA has sufficient iterations by computing the
running probability of cost-effectiveness over the last K iterations. If
the range exceeds a threshold, more iterations are needed.

## Usage

``` r
check_psa_convergence(
  psa_results,
  strategies,
  wtp = 1e+05,
  tail_fraction = 0.2,
  tolerance = 0.02
)
```

## Arguments

- psa_results:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$results.

- strategies:

  Character vector of strategy names.

- wtp:

  WTP threshold.

- tail_fraction:

  Fraction of iterations to use for the convergence window (default 0.2
  = last 20%).

- tolerance:

  Maximum acceptable range in running probability (default 0.02).

## Value

A data.frame with columns: category, check, status, details.
