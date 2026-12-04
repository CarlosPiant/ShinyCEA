# Run Distributional Cost-Effectiveness Analysis

Runs the model across subgroups defined by parameter overrides,
population shares, and baseline health levels. Computes per-subgroup and
population-weighted outcomes for each strategy, enabling equity
analysis.

## Usage

``` r
run_distributional_cea(model, base_params, subgroups, wtp = 1e+05)
```

## Arguments

- model:

  A `cea_model` object.

- base_params:

  Base-case parameter data.frame.

- subgroups:

  A named list of subgroups. Each element is a list with:

  overrides

  :   Named list of parameter overrides

  share

  :   Population share (all shares must sum to 1)

  baseline_qaly

  :   Baseline (no-treatment) per-capita health for equity weighting

- wtp:

  WTP threshold.

## Value

A list with:

- by_subgroup:

  Data.frame with Subgroup, Strategy, Cost, QALY, NMB, Share,
  Baseline_QALY

- population:

  Data.frame with Strategy, Cost, QALY, NMB (population-weighted)

- strategies:

  Character vector of strategy names

- wtp:

  WTP used
