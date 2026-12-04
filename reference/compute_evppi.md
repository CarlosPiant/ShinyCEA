# Compute Expected Value of Partial Perfect Information (EVPPI)

Estimates per-parameter EVPPI using a non-parametric GAM regression
approach (Strong et al. 2014). For each parameter, fits a GAM of NMB on
the parameter draws and computes the reduction in decision uncertainty.

## Usage

``` r
compute_evppi(
  psa_results,
  psa_draws,
  strategies,
  wtp = 1e+05,
  param_names = NULL
)
```

## Arguments

- psa_results:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$results.

- psa_draws:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$draws
  (parameter draws).

- strategies:

  Character vector of strategy names.

- wtp:

  Scalar WTP threshold.

- param_names:

  Optional subset of parameter names to evaluate. Defaults to all
  columns in psa_draws.

## Value

A data.frame with columns Parameter and EVPPI, sorted by EVPPI
descending.
