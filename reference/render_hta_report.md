# Render Full HTA Report

Master orchestrator: assembles all analysis sections into a single
Quarto document and optionally renders it. The generated `.qmd` file is
fully editable by the user before final rendering.

## Usage

``` r
render_hta_report(
  model,
  params_df = NULL,
  wtp = 1e+05,
  n_psa = 1000L,
  bia_config = NULL,
  scenarios = NULL,
  subgroups = NULL,
  title = NULL,
  author = "",
  format = c("html", "pdf", "docx", "revealjs"),
  output_dir = "hta_report",
  render = FALSE
)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame (defaults to model's default_params()).

- wtp:

  WTP threshold.

- n_psa:

  Number of PSA iterations. Set to 0 to skip PSA.

- bia_config:

  Optional list with `population`, `current_mix`, `new_mix`, `years` for
  BIA. Set to NULL to skip BIA.

- scenarios:

  Optional named list for scenario analysis.

- subgroups:

  Optional named list for subgroup analysis.

- title:

  Report title.

- author:

  Author name.

- format:

  Output format: "html" (default), "pdf", "docx", or "revealjs".

- output_dir:

  Directory for the report files.

- render:

  Logical; if TRUE, render the Quarto document. If FALSE, only generate
  the .qmd file for manual editing.

## Value

The path to the generated .qmd file (invisibly).
