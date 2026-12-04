# Run Multiple Scenarios

Runs deterministic analysis for a set of named scenarios, each defined
by a parameter modification relative to the base case.

## Usage

``` r
run_scenarios(model, base_params, scenarios, wtp = 1e+05, ref_strategy = NULL)
```

## Arguments

- model:

  A `cea_model` object.

- base_params:

  Base-case parameter data.frame.

- scenarios:

  A named list of scenarios. Each element is a named list of parameter
  overrides (e.g., `list(d_cost = 0, d_qaly = 0)`).

- wtp:

  WTP threshold.

- ref_strategy:

  Optional reference strategy. When `NULL`, the reference is the max-NMB
  strategy of the base case (`base_params`) and is kept for every
  scenario, so `ICER_vsRef` always compares against the same strategy
  (review finding D4: a per-scenario reference left the strategy of
  interest without an ICER).

## Value

A data.frame with columns: Scenario, Strategy, Cost, QALY, NMB,
ICER_vsRef, Reference.

## Examples

``` r
if (FALSE) { # \dontrun{
m <- cea_sick_sicker()
scenarios <- list(
  "Base case" = list(),
  "No discounting" = list(d_cost = 0, d_qaly = 0),
  "High drug cost" = list(drug_t1 = 800, drug_t2 = 1200)
)
run_scenarios(m, m$default_params(), scenarios, wtp = 100000)
} # }
```
