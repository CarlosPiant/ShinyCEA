# Draw a Full PSA Parameter Matrix

Generates an N x P matrix of parameter draws for probabilistic
sensitivity analysis. Supports optional correlation between parameters
via a Cholesky-transformed copula.

## Usage

``` r
sample_psa(param_df, n = 1000L, correlation = NULL)
```

## Arguments

- param_df:

  Parameter data.frame with standard columns.

- n:

  Number of PSA iterations.

- correlation:

  Optional correlation matrix or output from
  [`add_correlation()`](https://carlospiant.github.io/ShinyCEA/reference/add_correlation.md).
  If NULL, parameters are drawn independently.

## Value

A data.frame with N rows and one column per PSA-eligible parameter.

## Examples

``` r
params <- rbind(
  define_param("p_death", 0.05, se = 0.01, distribution = "beta"),
  define_param("c_drug", 5000, se = 1000, distribution = "gamma"),
  define_param("hr", 0.72, lower = 0.58, upper = 0.88, distribution = "lognormal")
)
draws <- sample_psa(params, n = 100)
```
