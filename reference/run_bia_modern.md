# Run Modern Budget Impact Analysis

Full BIA pipeline using structured population, market shares, uptake
curves, and cost components. Produces annual budget projections with
cost decomposition.

## Usage

``` r
run_bia_modern(
  population,
  shares,
  costs = NULL,
  uptake = NULL,
  model = NULL,
  params_df = NULL,
  horizon_years = NULL
)
```

## Arguments

- population:

  A `bia_population` object from
  [`define_population()`](https://carlospiant.github.io/ShinyCEA/reference/define_population.md).

- shares:

  A `bia_shares` object from
  [`define_market_shares()`](https://carlospiant.github.io/ShinyCEA/reference/define_market_shares.md).

- costs:

  A `bia_costs` object from
  [`define_cost_components()`](https://carlospiant.github.io/ShinyCEA/reference/define_cost_components.md),
  OR NULL to use per-patient costs from a CEA model.

- uptake:

  A list of yearly share vectors from
  [`define_uptake_curve()`](https://carlospiant.github.io/ShinyCEA/reference/define_uptake_curve.md),
  or NULL for linear uptake.

- model:

  Optional `cea_model` object. If provided (and costs is NULL),
  per-patient costs are extracted from the model's simulate() output.

- params_df:

  Parameter data.frame (required if model is provided).

- horizon_years:

  Model horizon in years, used to annualise the model's lifetime cost
  per patient (see
  [`run_bia()`](https://carlospiant.github.io/ShinyCEA/reference/run_bia.md));
  resolved from the model or the `time_horizon` parameter when `NULL`.

## Value

A list with:

- annual:

  Data.frame with Year, Scenario, Strategy, Patients, Per_Patient_Cost,
  Total_Cost

- impact:

  Data.frame with Year, Cost_Current, Cost_New, Budget_Impact

- by_component:

  Data.frame with Year, Scenario, Strategy, Component, Cost (if cost
  components provided)

- total_impact:

  Scalar total budget impact

- population:

  The population object used
