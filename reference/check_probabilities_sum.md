# Check Probability Parameters

Validates that probability-type parameters are in the range 0 to 1 and
that groups of mutually exclusive probabilities (e.g., transitions from
one state) sum to \<= 1.

## Usage

``` r
check_probabilities_sum(param_df, prob_groups = NULL)
```

## Arguments

- param_df:

  Parameter data.frame with 'name', 'base', and 'distribution' columns.

- prob_groups:

  Optional named list of character vectors. Each element names a group
  of parameters whose base values should sum to \<= 1. Example:
  `list("from_healthy" = c("p_HS", "p_HD"))`. If NULL, auto-detects
  groups from common prefixes.

## Value

A data.frame with columns: category, check, status, details.
