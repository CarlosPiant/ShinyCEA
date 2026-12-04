# Create a CEA Model

Create a CEA Model

## Usage

``` r
new_cea_model(
  info,
  params,
  simulate,
  diagram = NULL,
  description = NULL,
  composites = NULL,
  subgroups = NULL,
  scenarios = NULL,
  study = NULL
)
```

## Arguments

- info:

  A function returning list(key, name, strategies) and, optionally,
  `horizon` (model time horizon in years, used by
  [`run_bia()`](https://carlospiant.github.io/ShinyCEA/reference/run_bia.md)
  to turn the lifetime cost per patient into an annual cost).

- params:

  A function returning a tibble of default parameters.

- simulate:

  A function(pars, strategy) returning list(cost, qaly, trace?,
  survival?).

- diagram:

  Optional model diagram, shown on the Model Info tab of the app and in
  reports. One of: a path to an image file (PNG, JPG or SVG); a function
  that draws the diagram on the current graphics device (e.g.
  `function() plot(spec)` for a model built with ShinyModels); or a
  ggplot object. A drawing function may carry the attribute
  `"diagram_height"`, its preferred height in inches when 8 inches wide.

- description:

  Optional character string or path to a markdown file describing the
  model.

- composites:

  Optional named list of predefined weighted composites for the Weighted
  Comparator tab. Each element is a named numeric vector of strategy
  weights that sum to 1. Example:
  `list("Current SoC" = c(std = 0.6, t1 = 0.4), "New drug" = c(t2 = 1))`.

- subgroups:

  Optional named list of predefined subgroups for the Subgroups tab.
  Each element is a named list of parameter overrides. Example:
  `list("High risk" = list(p_prog = 0.1), "Low risk" = list(p_prog = 0.02))`.

- scenarios:

  Optional named list of predefined scenarios for the Scenarios tab.
  Each element is a named list of parameter overrides. Example:
  `list("No discount" = list(d_cost = 0, d_qaly = 0))`.

- study:

  Optional study details created with
  [`cea_study()`](https://carlospiant.github.io/ShinyCEA/reference/cea_study.md)
  (population, setting, perspective, comparators, currency, assumptions,
  ...): the context that the CHEERS reporting checklist asks for. Shown
  and editable in the Study tab of the app, and printed in reports.

## Value

A validated `cea_model` object.
