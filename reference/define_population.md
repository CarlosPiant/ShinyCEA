# Define Target Population for BIA

Creates a structured population object with prevalence/incidence, growth
rates, and eligibility criteria for budget impact analysis. Follows
ISPOR BIA Good Practices (Sullivan et al., 2014).

## Usage

``` r
define_population(
  total_population,
  prevalence,
  eligible_fraction = 1,
  incident_annual = 0,
  annual_growth = 0,
  mortality_rate = 0,
  years = 5L
)
```

## Arguments

- total_population:

  Total population base (e.g., health plan enrollment).

- prevalence:

  Disease prevalence (proportion, 0 to 1).

- eligible_fraction:

  Fraction of prevalent cases eligible for treatment (e.g., diagnosed,
  insured, meeting criteria). Default 1.

- incident_annual:

  Annual incident cases (absolute number). If provided, added to
  prevalent pool each year.

- annual_growth:

  Annual population growth rate (e.g., 0.02 for 2%). Default 0.

- mortality_rate:

  Annual disease-specific mortality rate for prevalent cases (reduces
  the pool each year). Default 0.

- years:

  Number of projection years. Default 5.

## Value

A `bia_population` list with `$eligible` (vector of eligible patients
per year) and all input parameters.

## Examples

``` r
pop <- define_population(
  total_population = 1000000,
  prevalence = 0.005,
  eligible_fraction = 0.80,
  incident_annual = 200,
  annual_growth = 0.01,
  mortality_rate = 0.05,
  years = 5
)
pop$eligible
#> [1] 4000 4000 4000 4000 4000
```
