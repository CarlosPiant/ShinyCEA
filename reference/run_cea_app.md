# Launch the ShinyCEA Application

Launches an interactive Shiny app for cost-effectiveness analysis.
Accepts one or more `cea_model` objects. When multiple models are
provided, the app includes a model selector dropdown.

## Usage

``` r
run_cea_app(..., models = NULL, launch.browser = TRUE)
```

## Arguments

- ...:

  One or more `cea_model` objects (created with
  [`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md)).
  If none are provided, launches with the bundled example models.

- models:

  Alternatively, a named list of `cea_model` objects.

- launch.browser:

  Logical; passed to
  [`shiny::shinyApp()`](https://rdrr.io/pkg/shiny/man/shinyApp.html).

## Value

A Shiny app object (invisibly).

## Examples

``` r
if (FALSE) { # \dontrun{
# Launch with bundled examples
run_cea_app()

# Launch with a single custom model
run_cea_app(my_model)

# Launch with multiple models
run_cea_app(cea_sick_sicker(), cea_partitioned_survival())
} # }
```
