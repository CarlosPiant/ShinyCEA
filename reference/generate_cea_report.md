# Generate a CEA Report (Word or PDF)

Renders a structured report from deterministic and/or PSA results. The
report includes all available tables and figures.

## Usage

``` r
generate_cea_report(
  output_file,
  format = c("word", "pdf"),
  model,
  det_result = NULL,
  psa_result = NULL,
  wtp = 1e+05,
  plots = list(),
  psa_summary_df = NULL,
  study = model$study,
  params_df = NULL,
  checklist = NULL,
  quiet = TRUE
)
```

## Arguments

- output_file:

  Path for the output file (e.g., "report.docx" or "report.pdf").

- format:

  One of "word" or "pdf".

- model:

  A `cea_model` object.

- det_result:

  Output from
  [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md),
  or NULL.

- psa_result:

  Output from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md),
  or NULL.

- wtp:

  WTP threshold used in the analysis.

- plots:

  A named list of ggplot objects to include. Recognized names: tornado,
  ce_plane, ceac, frontier, survival, traces, threshold.

- psa_summary_df:

  Optional data.frame of PSA summary statistics.

- study:

  Study details
  ([`cea_study()`](https://carlospiant.github.io/ShinyCEA/reference/cea_study.md))
  printed in a "Study details" section; defaults to those stored in the
  model. The model diagram, when the model has one, is printed with
  them.

- params_df:

  Optional parameter table, printed as an appendix with its `source` and
  `note` columns.

- checklist:

  Optional output of
  [`cheers_checklist()`](https://carlospiant.github.io/ShinyCEA/reference/cheers_checklist.md),
  printed as an appendix.

- quiet:

  Logical; suppress rmarkdown rendering messages?

## Value

The path to the rendered file (invisibly).
