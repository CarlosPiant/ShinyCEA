# Derive Beta Distribution Parameters

Computes the alpha and beta shape parameters of a Beta distribution from
a mean and either a 95% confidence interval or a standard error.

## Usage

``` r
derive_beta(mean, lower = NA, upper = NA, se = NA)
```

## Arguments

- mean:

  Mean of the parameter (must be in (0, 1)).

- lower:

  Lower bound of 95% CI (optional).

- upper:

  Upper bound of 95% CI (optional).

- se:

  Standard error (optional; used if bounds not given).

## Value

A named numeric vector with `alpha` and `beta`.

## Examples

``` r
derive_beta(mean = 0.3, lower = 0.2, upper = 0.4)
#>    alpha     beta 
#> 23.90208 55.77152 
derive_beta(mean = 0.3, se = 0.05)
#> alpha  beta 
#>  24.9  58.1 
```
