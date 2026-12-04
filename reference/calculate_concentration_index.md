# Calculate Health Concentration Index

Computes the concentration index measuring the degree to which health
benefits are concentrated among advantaged or disadvantaged subgroups. C
= 0 is perfectly equal; C \< 0 is pro-poor (benefits go to worse-off); C
\> 0 is pro-rich (Wagstaff, 2002; O'Donnell et al., 2008).

## Usage

``` r
calculate_concentration_index(
  dcea_result,
  strategy = NULL,
  rank_by = "baseline"
)
```

## Arguments

- dcea_result:

  Output from
  [`run_distributional_cea()`](https://carlospiant.github.io/ShinyCEA/reference/run_distributional_cea.md).

- strategy:

  Strategy to evaluate (single string).

- rank_by:

  What to rank subgroups by: "baseline" (baseline_qaly, default) or a
  parameter name from the subgroup overrides.

## Value

A list with `$index` (scalar), `$interpretation` (string), and
`$by_subgroup` (data.frame with ranks and contributions).
