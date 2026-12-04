# Generate Comprehensive Validation Report

Runs all validation checks on a model and compiles results into a
structured report with summary scores. Optionally exports to markdown.

## Usage

``` r
generate_validation_report(
  model,
  params_df = NULL,
  wtp = 1e+05,
  prob_groups = NULL,
  output_file = NULL
)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame (defaults to model's default_params()).

- wtp:

  WTP threshold.

- prob_groups:

  Optional probability groups for
  [`check_probabilities_sum()`](https://carlospiant.github.io/ShinyCEA/reference/check_probabilities_sum.md).

- output_file:

  Optional path to write a markdown report.

## Value

A list with `$summary` (counts), `$details` (full results table),
`$score` (0-100), and `$output_file` if exported.
