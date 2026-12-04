# Helper to Build a Parameter Row

Helper to Build a Parameter Row

## Usage

``` r
cea_param(
  name,
  mean,
  lower,
  upper,
  base = mean,
  distribution = "fixed",
  include_psa = TRUE,
  include_tornado = TRUE,
  source = NA_character_,
  note = NA_character_
)
```

## Arguments

- name:

  Parameter name.

- mean:

  Mean value.

- lower:

  Lower bound (for PSA/tornado).

- upper:

  Upper bound (for PSA/tornado).

- base:

  Base-case value (defaults to mean).

- distribution:

  Distribution for PSA sampling.

- include_psa:

  Include in PSA?

- include_tornado:

  Include in tornado?

- source:

  Where the value comes from (a reference, a dataset, expert opinion).
  Reported in the parameter table of reports and checked by
  [`cheers_checklist()`](https://carlospiant.github.io/ShinyCEA/reference/cheers_checklist.md).

- note:

  Free-text note, e.g. how the value was derived from its source or why
  the distribution was chosen.

## Value

A single-row tibble.
