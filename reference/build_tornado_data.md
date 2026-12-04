# Build Tornado Data (One-Way Sensitivity)

Build Tornado Data (One-Way Sensitivity)

## Usage

``` r
build_tornado_data(
  params_df,
  base_pars,
  model,
  ref,
  target,
  metric = c("INB", "ICER"),
  wtp = 1e+05
)
```

## Arguments

- params_df:

  Parameter data.frame (filtered to include_tornado == TRUE).

- base_pars:

  Named list of base-case parameters.

- model:

  A `cea_model` object.

- ref:

  Reference strategy.

- target:

  Target strategy.

- metric:

  Either "INB" or "ICER".

- wtp:

  WTP threshold.

## Value

A data.frame with columns: name, bound, value, base. Attribute "diag"
has diagnostics.
