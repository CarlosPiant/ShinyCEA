# Survival Curves from a Deterministic Run

Collects the survival curves of every strategy of a deterministic run
into one data frame, ready for
[`plot_survival()`](https://carlospiant.github.io/ShinyCEA/reference/plot_survival.md).
A model's own `survival` output is used when present; otherwise overall
survival is derived from the death column of its cohort trace.

## Usage

``` r
cea_survival_data(det_result, params_df = NULL)
```

## Arguments

- det_result:

  Result of
  [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md).

- params_df:

  Optional parameter table. Used only to read the cycle length
  (`cycle_length` in years or `cycle_length_months`) when survival has
  to be derived from a trace; defaults to 1 year.

## Value

A data frame with columns `time`, `surv`, `curve`, `strategy`, or `NULL`
when no strategy provides survival information.

## Examples

``` r
m <- cea_sick_sicker()
det <- run_deterministic(m, m$default_params())
head(cea_survival_data(det, m$default_params()))
#>   time      surv curve strategy
#> 1 0.00 1.0000000    OS      std
#> 2 0.25 0.9950000    OS      std
#> 3 0.50 0.9894250    OS      std
#> 4 0.75 0.9831729    OS      std
#> 5 1.00 0.9761717    OS      std
#> 6 1.25 0.9683751    OS      std
```
