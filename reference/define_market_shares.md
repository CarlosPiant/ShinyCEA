# Define Market Shares for BIA

Creates a structured market share object for current and new scenarios.

## Usage

``` r
define_market_shares(current, new_target)
```

## Arguments

- current:

  Named numeric vector of current market shares by strategy (must sum to
  1).

- new_target:

  Named numeric vector of target market shares under the new scenario
  (must sum to 1).

## Value

A `bia_shares` list.

## Examples

``` r
shares <- define_market_shares(
  current = c(std = 0.60, trt_A = 0.30, trt_B = 0.10),
  new_target = c(std = 0.30, trt_A = 0.20, trt_B = 0.10, new_drug = 0.40)
)
```
