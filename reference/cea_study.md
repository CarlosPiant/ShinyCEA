# Study Details of a Cost-Effectiveness Analysis

Records the context of an analysis: the items of the CHEERS 2022
reporting checklist that results alone cannot supply. Pass the result to
[`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md)
(`study = `); the app shows it in the Study tab, where it can be
completed, and reports print it. All fields are optional; see
[`cheers_checklist()`](https://carlospiant.github.io/ShinyCEA/reference/cheers_checklist.md)
for what is still missing.

## Usage

``` r
cea_study(
  author = NULL,
  objective = NULL,
  analysis_plan = NULL,
  population = NULL,
  setting = NULL,
  comparators = NULL,
  perspective = NULL,
  time_horizon = NULL,
  discount_rate = NULL,
  outcome = NULL,
  outcome_measurement = NULL,
  outcome_valuation = NULL,
  costing = NULL,
  currency = NULL,
  price_year = NULL,
  currency_conversion = NULL,
  model_rationale = NULL,
  assumptions = NULL,
  engagement = NULL,
  funding = NULL,
  conflicts = NULL
)
```

## Arguments

- author:

  Author(s) of the analysis.

- objective:

  Background and objectives: the decision problem.

- analysis_plan:

  Whether a health economic analysis plan was developed and where it is
  available.

- population:

  Study population (age, sex, disease, stage).

- setting:

  Setting and location (country, health system, care setting).

- comparators:

  Named character vector describing each strategy, named by strategy
  (e.g. `c(std = "Standard care", t1 = "Drug A, 10 mg daily")`).

- perspective:

  Perspective of the analysis (e.g. health-care payer).

- time_horizon:

  Time horizon and why it is appropriate.

- discount_rate:

  Discount rate(s) for costs and outcomes, with rationale.

- outcome:

  Outcome(s) used as the measure of benefit (e.g. QALYs).

- outcome_measurement:

  How the outcomes were measured.

- outcome_valuation:

  Population and methods used to value outcomes (e.g. instrument and
  value set).

- costing:

  How resources were measured and costs valued.

- currency:

  Currency of the costs (e.g. "USD").

- price_year:

  Price year of the costs.

- currency_conversion:

  How costs were inflated or converted, if they were.

- model_rationale:

  Rationale for and description of the model, and where it is available.

- assumptions:

  Character vector of assumptions, one element each.

- engagement:

  Approach to engagement with patients and others affected.

- funding:

  Source of funding and the funder's role.

- conflicts:

  Conflicts of interest.

## Value

A `cea_study` object: a list holding the fields that were filled.

## References

Husereau D, Drummond M, Augustovski F, et al. Consolidated Health
Economic Evaluation Reporting Standards 2022 (CHEERS 2022) statement.
*Value in Health*. 2022;25(1):3-9.

## Examples

``` r
study <- cea_study(
  population = "Adults aged 50 with early disease",
  setting = "United States, outpatient care",
  perspective = "Health-care payer",
  comparators = c(std = "Standard care", t1 = "Treatment 1"),
  currency = "USD", price_year = "2024",
  assumptions = c("Constant transition probabilities", "No treatment waning")
)
study
#> CEA study details: 7 field(s) filled
#>   Study population: Adults aged 50 with early disease
#>   Setting and location: United States, outpatient care
#>   Strategy: std: Standard care
#>   Strategy: t1: Treatment 1
#>   Perspective: Health-care payer
#>   Currency: USD
#>   Price year: 2024
#>   Assumptions: Constant transition probabilities; No treatment waning
```
