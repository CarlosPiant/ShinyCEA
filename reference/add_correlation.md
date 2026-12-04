# Add Correlation Structure to Parameters

Creates a named correlation matrix for use with
[`sample_psa()`](https://carlospiant.github.io/ShinyCEA/reference/sample_psa.md).
Parameters not listed are assumed independent (correlation = 0).

## Usage

``` r
add_correlation(..., pairs = NULL)
```

## Arguments

- ...:

  Named pairs or a single matrix. If pairs, use the form
  `add_correlation(c("param_a", "param_b"), 0.5, c("param_b", "param_c"), -0.3)`.

- pairs:

  A list of lists, each with `params` (character vector of length 2) and
  `rho` (correlation coefficient).

## Value

A list with `matrix` (the correlation matrix) and `pairs` (input pairs).

## Examples

``` r
corr <- add_correlation(pairs = list(
  list(params = c("p_death", "p_prog"), rho = 0.4),
  list(params = c("c_drug", "c_admin"), rho = 0.6)
))
```
