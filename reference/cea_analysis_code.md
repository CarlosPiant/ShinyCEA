# R Code Reproducing an Analysis of the App

Builds a commented R script that reproduces, outside the app, the
analysis of one tab (or of all tabs) with the model, parameter values
and settings currently selected in the app.

## Usage

``` r
cea_analysis_code(tab, state)
```

## Arguments

- tab:

  Name of the tab as reported by `input$main_tabs` (e.g. `"CEAC"`), or
  `"full"` for one script covering every tab.

- state:

  A list describing the app state. Used fields: `model_code` (expression
  that creates the model, as a string), `model_name`, `strategies`,
  `default_params`, `params`, `wtp`, `ref_mode`, `ref_pinned`, `psa_n`,
  `psa_seed`, `palette_choice`, `palette_custom`, and the inputs and
  stores of the tabs. Missing fields fall back to the app defaults.

## Value

A character vector, one element per line of code.
