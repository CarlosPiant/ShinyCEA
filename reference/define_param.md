# Define a Parameter with Rich Metadata

Extended version of
[`cea_param()`](https://carlospiant.github.io/ShinyCEA/reference/cea_param.md)
that accepts standard errors, confidence intervals, source citations,
and parameter groups. Automatically derives distribution shape
parameters from the provided evidence.

## Usage

``` r
define_param(
  name,
  mean,
  lower = NA,
  upper = NA,
  se = NA,
  base = mean,
  distribution = "fixed",
  include_psa = TRUE,
  include_tornado = TRUE,
  group = NA_character_,
  source = NA_character_,
  description = NA_character_
)
```

## Arguments

- name:

  Parameter name.

- mean:

  Mean (point estimate).

- lower:

  Lower bound of 95% CI (optional if `se` given).

- upper:

  Upper bound of 95% CI (optional if `se` given).

- se:

  Standard error (optional; if provided and bounds are missing, bounds
  are derived as mean +/- 1.96\*SE).

- base:

  Base-case value (defaults to mean).

- distribution:

  Distribution for PSA: "beta", "gamma", "lognormal", "normal",
  "uniform", "triangular", "pert", or "fixed".

- include_psa:

  Include in PSA? Default TRUE.

- include_tornado:

  Include in tornado? Default TRUE.

- group:

  Optional group label for organizing parameters (e.g., "Costs",
  "Utilities", "Treatment effects").

- source:

  Optional source citation string.

- description:

  Optional plain-text description of the parameter.

## Value

A single-row data.frame with all standard columns plus `se`, `group`,
`source`, `description`, and derived shape columns (`shape1`, `shape2`).

## Examples

``` r
define_param("p_death", 0.05, se = 0.01, distribution = "beta",
             group = "Probabilities", source = "Smith et al. 2023")
#>      name mean  lower  upper   se base distribution include_psa include_tornado
#> 1 p_death 0.05 0.0304 0.0696 0.01 0.05         beta        TRUE            TRUE
#>   shape1 shape2         group            source description
#> 1   23.7  450.3 Probabilities Smith et al. 2023        <NA>

define_param("c_drug", 5000, lower = 3000, upper = 8000,
             distribution = "gamma", group = "Costs")
#>     name mean lower upper      se base distribution include_psa include_tornado
#> 1 c_drug 5000  3000  8000 1275.51 5000        gamma        TRUE            TRUE
#>    shape1     shape2 group source description
#> 1 15.3664 0.00307328 Costs   <NA>        <NA>

define_param("hr_os", 0.72, lower = 0.58, upper = 0.88,
             distribution = "lognormal", group = "Treatment effects",
             source = "VISION trial")
#>    name mean lower upper         se base distribution include_psa
#> 1 hr_os 0.72  0.58  0.88 0.07653061 0.72    lognormal        TRUE
#>   include_tornado     shape1    shape2             group       source
#> 1            TRUE -0.3285041 0.1063524 Treatment effects VISION trial
#>   description
#> 1        <NA>
```
