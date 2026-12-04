# Create BIA Report Section (Quarto)

Generates a Quarto section with budget impact analysis results.

## Usage

``` r
create_bia_report(bia_collected, output_dir = "report_figures")
```

## Arguments

- bia_collected:

  Output from
  [`collect_bia_results()`](https://carlospiant.github.io/ShinyCEA/reference/collect_bia_results.md).

- output_dir:

  Directory to save plots.

## Value

Character vector of Quarto markdown lines.
