# Generate Annual Budget Table

Creates a formatted annual budget table suitable for reports and HTA
submissions. Shows current costs, new costs, incremental impact, and
cumulative impact by year.

## Usage

``` r
table_annual_budget(bia_result)
```

## Arguments

- bia_result:

  Output from
  [`run_bia_modern()`](https://carlospiant.github.io/ShinyCEA/reference/run_bia_modern.md).

## Value

A data.frame with Year, Eligible_Patients, Cost_Current, Cost_New,
Annual_Impact, Cumulative_Impact columns.
