# Define Uptake Curve for BIA

Creates a time-varying market share trajectory from current to target
over the projection period. Supports linear, S-curve (logistic), and
custom trajectories.

## Usage

``` r
define_uptake_curve(
  shares,
  years = 5L,
  shape = c("linear", "s_curve", "immediate"),
  midpoint = NULL,
  steepness = 2
)
```

## Arguments

- shares:

  A `bia_shares` object from
  [`define_market_shares()`](https://carlospiant.github.io/ShinyCEA/reference/define_market_shares.md).

- years:

  Number of projection years.

- shape:

  One of "linear" (default), "s_curve" (logistic), or "immediate".

- midpoint:

  For s_curve: year at which uptake reaches 50% of target. Default is
  years/2.

- steepness:

  For s_curve: steepness parameter (higher = steeper). Default 2.

## Value

A list of length `years`, each element a named numeric vector of shares
for the new scenario.

## Examples

``` r
shares <- define_market_shares(
  current = c(std = 1),
  new_target = c(std = 0.4, new = 0.6)
)
uptake <- define_uptake_curve(shares, years = 5, shape = "s_curve")
```
