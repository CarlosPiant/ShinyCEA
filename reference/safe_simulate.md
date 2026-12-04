# Safe Simulate Wrapper

Runs model\$simulate() with error handling, returning NULL on failure.

## Usage

``` r
safe_simulate(model, pars, strategy)
```

## Arguments

- model:

  A `cea_model` object.

- pars:

  Named list of parameter values.

- strategy:

  Character string naming the strategy.

## Value

A list with cost, qaly, and optionally trace/survival, or NULL on
failure.
