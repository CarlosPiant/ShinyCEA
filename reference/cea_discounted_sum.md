# Apply Discounting to Per-Cycle Payoffs

Multiplies a vector of per-cycle values by discount weights and returns
the sum. Convenience wrapper around
[`cea_discount_weights()`](https://carlospiant.github.io/ShinyCEA/reference/cea_discount_weights.md).

## Usage

``` r
cea_discounted_sum(values, rate = 0.03, cycle_length = 1)
```

## Arguments

- values:

  Numeric vector of per-cycle payoffs (costs or QALYs).

- rate:

  Annual discount rate.

- cycle_length:

  Cycle length in years.

## Value

A single discounted total (scalar).
