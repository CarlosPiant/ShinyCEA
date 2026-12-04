# Run Weighted Comparator Analysis

Combines multiple strategies into weighted composites (e.g., by market
share, clinical guideline mix, or formulary distribution) and compares
them against individual strategies or other composites. This is useful
when:

- The relevant comparator is the current standard of care, which is a
  mix of treatments (e.g., 60\\

- A new intervention replaces a portfolio of existing treatments.

- You want to compare a single new drug vs. the weighted average of all
  current options.

## Usage

``` r
run_weighted_analysis(model, params_df, composites, wtp = 1e+05)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame (with 'name' and 'base' columns).

- composites:

  A named list of composites. Each composite is a named numeric vector
  of strategy weights (must sum to 1). Example:
  `list("Current SoC" = c(std = 0.6, t1 = 0.3, t2 = 0.1))`. Individual
  strategies can also be included by giving them weight 1:
  `list("New Drug" = c(t4 = 1))`.

- wtp:

  WTP threshold.

## Value

A list with:

- composites:

  Data.frame with Composite, Cost, QALY, NMB columns

- pairwise:

  Data.frame of all pairwise incremental comparisons

- details:

  Data.frame with per-strategy contributions within each composite

## Examples

``` r
if (FALSE) { # \dontrun{
m <- cea_sick_sicker()
composites <- list(
  "Current mix" = c(std = 0.6, t1 = 0.2, t2 = 0.1, t3 = 0.1),
  "New drug alone" = c(t4 = 1),
  "New protocol" = c(t4 = 0.7, t2 = 0.3)
)
run_weighted_analysis(m, m$default_params(), composites, wtp = 100000)
} # }
```
