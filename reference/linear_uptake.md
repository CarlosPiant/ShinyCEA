# Generate Linear Uptake Mix

Creates a list of yearly market share vectors that linearly transition
from a starting mix to a target mix over the specified years.

## Usage

``` r
linear_uptake(from, to, years = 5L)
```

## Arguments

- from:

  Named numeric vector of starting shares.

- to:

  Named numeric vector of target shares.

- years:

  Number of years for the transition.

## Value

A list of length `years`, each element a named numeric vector.
