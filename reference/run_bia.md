# Run Budget Impact Analysis

Projects total budget impact over a time horizon given a target
population, market uptake curve, and per-patient costs from the CEA
model. Follows ISPOR BIA Good Practices (Sullivan et al. 2014, Mauskopf
et al. 2017).

## Usage

``` r
run_bia(
  model,
  params_df,
  population,
  current_mix,
  new_mix,
  years = 5L,
  annual_growth = 0,
  horizon_years = NULL
)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- population:

  Total eligible population size.

- current_mix:

  Named numeric vector of current market shares by strategy (must sum to
  1). Names must match strategy names in the model.

- new_mix:

  Named numeric vector of market shares under the new scenario (must sum
  to 1), OR a list of such vectors (one per year) for time-varying
  uptake.

- years:

  Number of years to project (default 5).

- annual_growth:

  Annual population growth rate (default 0).

- horizon_years:

  Length in years of the model's time horizon. The model's
  [`simulate()`](https://rdrr.io/r/stats/simulate.html) returns the
  (discounted) cost per patient over its whole horizon; the BIA needs a
  cost per patient per year, so the lifetime cost is divided by this
  horizon (an average annual cost). Taken from `model$info()$horizon` or
  the `time_horizon` parameter when `NULL`. (Review finding D1: the
  lifetime cost used to be charged every year.)

## Value

A list with:

- annual:

  Data.frame with Year, Strategy, Patients, Cost columns for both
  scenarios

- impact:

  Data.frame with Year, Cost_Current, Cost_New, Budget_Impact

- total_impact:

  Scalar total budget impact across all years
