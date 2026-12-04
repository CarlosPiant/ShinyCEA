# Derive Gamma Distribution Parameters

Computes the shape and rate parameters of a Gamma distribution from a
mean and standard error (or 95% CI).

## Usage

``` r
derive_gamma(mean, se = NA, lower = NA, upper = NA)
```

## Arguments

- mean:

  Mean of the parameter (must be \> 0).

- se:

  Standard error (optional).

- lower:

  Lower bound of 95% CI (optional).

- upper:

  Upper bound of 95% CI (optional).

## Value

A named numeric vector with `shape` and `rate`.

## Examples

``` r
derive_gamma(mean = 5000, se = 1000)
#>  shape   rate 
#> 25.000  0.005 
derive_gamma(mean = 5000, lower = 3000, upper = 8000)
#>       shape        rate 
#> 15.36640000  0.00307328 
```
