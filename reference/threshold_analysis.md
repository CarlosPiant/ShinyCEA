# One-Way Threshold Analysis

One-Way Threshold Analysis

## Usage

``` r
threshold_analysis(
  model,
  base_pars,
  param_name,
  ref,
  target,
  range_min,
  range_max,
  n_points = 30,
  wtp = 1e+05,
  mode = c("icer", "inb")
)
```

## Arguments

- model:

  A `cea_model` object.

- base_pars:

  Named list of base-case parameters.

- param_name:

  Name of the parameter to vary.

- ref:

  Reference strategy.

- target:

  Target strategy.

- range_min:

  Minimum parameter value.

- range_max:

  Maximum parameter value.

- n_points:

  Number of grid points.

- wtp:

  WTP threshold.

- mode:

  "icer" or "inb".

## Value

A list with grid (data.frame), threshold value, and message.
