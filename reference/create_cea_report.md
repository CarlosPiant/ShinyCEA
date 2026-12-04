# Create CEA Report Section (Quarto)

Generates a Quarto (.qmd) section with deterministic CEA results.

## Usage

``` r
create_cea_report(cea_collected, output_dir = "report_figures")
```

## Arguments

- cea_collected:

  Output from
  [`collect_cea_results()`](https://carlospiant.github.io/ShinyCEA/reference/collect_cea_results.md).

- output_dir:

  Directory to save plots. Created if needed.

## Value

Character vector of Quarto markdown lines.
