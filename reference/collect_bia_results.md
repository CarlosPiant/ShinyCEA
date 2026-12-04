# Collect BIA Results

Runs BIA and packages outputs for reporting.

## Usage

``` r
collect_bia_results(
  model,
  params_df,
  population,
  current_mix,
  new_mix,
  years = 5L
)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- population:

  Either a `bia_population` object or a scalar population size.

- current_mix:

  Named numeric vector of current market shares.

- new_mix:

  Named numeric vector of new market shares.

- years:

  Number of projection years.

## Value

A list with `$bia`, `$plots`, `$tables`.
