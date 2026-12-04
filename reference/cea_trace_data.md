# State Occupancy (Cohort Trace) from a Deterministic Run

Collects the cohort trace of every strategy of a deterministic run into
one long data frame, ready for
[`plot_trace()`](https://carlospiant.github.io/ShinyCEA/reference/plot_trace.md).
For models that return survival curves instead of a trace, state
occupancy is derived from the curves.

## Usage

``` r
cea_trace_data(det_result, params_df = NULL)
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

A data frame with columns `strategy`, `time`, `state`, `prob`, or `NULL`
when no strategy provides a trace or survival curves.

## Examples

``` r
m <- cea_sick_sicker()
det <- run_deterministic(m, m$default_params())
head(cea_trace_data(det, m$default_params()))
#>   strategy time state      prob
#> 1      std 0.00     H 1.0000000
#> 2      std 0.25     H 0.9550000
#> 3      std 0.50     H 0.9120250
#> 4      std 0.75     H 0.8709839
#> 5      std 1.00     H 0.8317896
#> 6      std 1.25     H 0.7943591
```
