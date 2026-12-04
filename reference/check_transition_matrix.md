# Check Transition Matrix Properties

Validates that a Markov trace or transition matrix satisfies standard
properties: rows sum to 1, no negative entries, absorbing states stay
absorbing, and death is monotone non-decreasing.

## Usage

``` r
check_transition_matrix(trace, tol = 1e-04)
```

## Arguments

- trace:

  A matrix (rows = cycles, columns = states) from a model's simulate()
  output, OR a square transition matrix.

- tol:

  Tolerance for row-sum checks. Default 1e-4.

## Value

A data.frame with columns: category, check, status, details.
