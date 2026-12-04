# Run Subgroup Analysis

Runs the CEA model for user-defined subgroups, each with its own
parameter overrides (e.g., different baseline risk, age-specific
utilities). Returns a data.frame suitable for forest-plot display and
comparison.

## Usage

``` r
run_subgroups(model, base_params, subgroups, target, ref, wtp = 1e+05)
```

## Arguments

- model:

  A `cea_model` object.

- base_params:

  Base-case parameter data.frame.

- subgroups:

  A named list of subgroups. Each element is a named list of parameter
  overrides. Use [`list()`](https://rdrr.io/r/base/list.html) for the
  overall population.

- target:

  Target strategy for ICER/INB computation.

- ref:

  Reference strategy.

- wtp:

  WTP threshold.

## Value

A data.frame with columns: Subgroup, Strategy, Cost, QALY, NMB, ICER,
IncCost, IncQALY.

## Examples

``` r
if (FALSE) { # \dontrun{
m <- cea_sick_sicker()
subgroups <- list(
  "Overall" = list(),
  "High risk" = list(p_HS_std = 0.08, p_S1S2_std = 0.10),
  "Low risk" = list(p_HS_std = 0.02, p_S1S2_std = 0.03),
  "Elderly" = list(u_H = 0.75, u_S1 = 0.55, p_HD_std = 0.01)
)
run_subgroups(m, m$default_params(), subgroups,
              target = "t1", ref = "std", wtp = 100000)
} # }
```
