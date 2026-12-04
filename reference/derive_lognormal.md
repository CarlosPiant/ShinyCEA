# Derive Log-Normal Parameters from HR and CI

Computes the meanlog and sdlog parameters of a log-normal distribution
from a hazard ratio (or relative risk) point estimate and its 95%
confidence interval. This is the standard approach for sampling
treatment effects in PSA (Briggs et al., 2006).

## Usage

``` r
derive_lognormal(hr, lower = NA, upper = NA, se = NA)
```

## Arguments

- hr:

  Point estimate (hazard ratio, relative risk, or odds ratio).

- lower:

  Lower bound of 95% CI.

- upper:

  Upper bound of 95% CI.

- se:

  Standard error on the log scale (optional; used if CI not given).

## Value

A named numeric vector with `meanlog` and `sdlog`.

## Examples

``` r
derive_lognormal(hr = 0.72, lower = 0.58, upper = 0.88)
#>    meanlog      sdlog 
#> -0.3285041  0.1063524 
derive_lognormal(hr = 0.62, lower = 0.50, upper = 0.75)
#>    meanlog      sdlog 
#> -0.4780358  0.1034369 
```
