# Build the CEA App Server

Build the CEA App Server

## Usage

``` r
cea_app_server(models, model_code = NULL)
```

## Arguments

- models:

  Named list of cea_model objects.

- model_code:

  Optional character vector named like `models`: the R expression that
  creates each model (e.g. `"cea_sick_sicker()"`), used by the "R code"
  export. `NULL` or `NA` entries give a placeholder line.

## Value

A Shiny server function.
