# Model Validation, QA and Auditing

Decision-analytic models in CEA must be verified and validated before
their results inform policy. Errors in transition probabilities,
discounting, dominance classification, or PSA distributions can silently
produce wrong conclusions. ShinyCEA provides a suite of automated checks
that cover the full model lifecycle, following the AdViSHE framework
(Vemer et al., 2016) and ISPOR-SMDM good modeling practices (Eddy et
al., 2012).

This vignette demonstrates every validation function and how to generate
a comprehensive quality report.

## Validation Suite Overview

| Function | What it checks | When to run |
|:---|:---|:---|
| [`check_transition_matrix()`](https://carlospiant.github.io/ShinyCEA/reference/check_transition_matrix.md) | Trace: rows sum to 1, non-negative, death monotone | After first simulate() |
| [`check_probabilities_sum()`](https://carlospiant.github.io/ShinyCEA/reference/check_probabilities_sum.md) | Prob params in \[0,1\], groups sum to \<=1 | After defining parameters |
| [`check_discounting()`](https://carlospiant.github.io/ShinyCEA/reference/check_discounting.md) | Undiscounted \>= discounted, rate in range | After model construction |
| [`check_psa_inputs()`](https://carlospiant.github.io/ShinyCEA/reference/check_psa_inputs.md) | Distribution-domain consistency, bounds present | Before running PSA |
| [`check_dominance_logic()`](https://carlospiant.github.io/ShinyCEA/reference/check_dominance_logic.md) | Dominated correctly identified, ICERs monotone | After deterministic run |
| [`validate_model_outputs()`](https://carlospiant.github.io/ShinyCEA/reference/validate_model_outputs.md) | Costs/QALYs non-negative, survival valid | After first run |
| [`generate_validation_report()`](https://carlospiant.github.io/ShinyCEA/reference/generate_validation_report.md) | All of the above + score | Before publication |

## Setup

``` r

library(ShinyCEA)
m <- cea_sick_sicker()
params <- m$default_params()
```

## 1. Transition Matrix Checks

For Markov cohort models, the trace matrix must satisfy fundamental
properties. Every row represents a cycle’s state distribution and must
sum to 1. No entry can be negative. The death state must be monotone
non-decreasing (people don’t come back from death).

``` r

pars <- stats::setNames(as.list(params$base), params$name)
res <- m$simulate(pars, "std")

checks <- check_transition_matrix(res$trace)
checks[, c("check", "status", "details")]
#>                            check status          details
#> 1                Trace available   PASS           41 x 4
#> 2           Non-negative entries   PASS                 
#> 3                  Rows sum to 1   PASS Max deviation: 0
#> 4    'D' monotone non-decreasing   PASS                 
#> 5 Initial distribution sums to 1   PASS
```

For partitioned survival models (no trace returned), the function
reports the absence rather than failing:

``` r

m_ps <- cea_partitioned_survival()
pars_ps <- stats::setNames(as.list(m_ps$default_params()$base),
                            m_ps$default_params()$name)
res_ps <- m_ps$simulate(pars_ps, "std")
check_transition_matrix(res_ps$trace)[, c("check", "status")]
#>             check status
#> 1 Trace available   WARN
```

## 2. Probability Checks

Probabilities must be in \[0, 1\], and groups of mutually exclusive
transition probabilities from the same state must sum to at most 1.

``` r

checks <- check_probabilities_sum(params)
checks[, c("check", "status", "details")]
#>                        check status                        details
#> 1   Probability params found   PASS 8 probability-type parameters.
#> 2 All probabilities in [0,1]   PASS
```

You can specify custom groups when auto-detection doesn’t capture your
model’s state-transition structure:

``` r

custom_groups <- list(
  "from_H" = c("p_HS_std", "p_HD_std"),
  "from_S1" = c("p_S1S2_std", "p_S1D_std")
)
checks <- check_probabilities_sum(params, prob_groups = custom_groups)
checks[checks$check != "Probability params found", c("check", "status", "details")]
#>                        check status     details
#> 2 All probabilities in [0,1]   PASS            
#> 3    Group 'from_H' sum <= 1   PASS Sum = 0.045
#> 4   Group 'from_S1' sum <= 1   PASS  Sum = 0.08
```

### Common errors caught

- A probability of 1.5 (data entry error)
- Three transitions from one state summing to 1.2 (missing complement)
- A negative probability (sign error in a formula)

## 3. Discounting Checks

Discounting should reduce future costs and QALYs. The check compares
outputs with and without discounting and verifies that discount rate
parameters exist and are in a reasonable range.

``` r

checks <- check_discounting(m, params)
checks[, c("check", "status", "details")]
#>                             check status          details
#> 1     Discount parameters present   PASS   d_cost, d_qaly
#> 2      d_cost in reasonable range   PASS     Value = 0.03
#> 3      d_qaly in reasonable range   PASS     Value = 0.03
#> 4 Undiscounted cost >= discounted   PASS   $4720 vs $4028
#> 5 Undiscounted QALY >= discounted   PASS 6.0382 vs 5.3372
```

### What this catches

- Discounting applied in the wrong direction (discounted \>
  undiscounted)
- Discount rate set to an implausible value (e.g., 30%)
- Missing discount rate parameter (model always uses 0%)

## 4. PSA Input Validation

Before running a 10,000-iteration PSA, verify that every PSA-eligible
parameter has an appropriate distribution, domain-consistent bounds, and
reasonable uncertainty width.

``` r

checks <- check_psa_inputs(params)
checks[, c("check", "status", "details")]
#>                           check status
#> 1           PSA-eligible params   PASS
#> 2 No fixed distributions in PSA   PASS
#> 3  All distributions recognized   PASS
#> 4    All PSA params have bounds   PASS
#> 5            Domain consistency   PASS
#>                                      details
#> 1                             23 parameters.
#> 2                                           
#> 3                                           
#> 4                                           
#> 5 All distributions match parameter domains.
```

### Common errors caught

- Beta distribution with mean outside (0, 1)
- Gamma distribution with negative mean
- `include_psa = TRUE` but `distribution = "fixed"`
- Bounds spanning 10x the mean (excessively wide uncertainty)
- No bounds or SE provided (can’t derive distribution shape)

## 5. Dominance Logic

After running the deterministic analysis, verify that the frontier
analysis correctly classifies strategies as dominated, extendedly
dominated, or on the frontier.

``` r

det <- run_deterministic(m, params, wtp = 100000)
checks <- check_dominance_logic(det)
checks[, c("check", "status", "details")]
#>                           check status
#> 1     Frontier status available   PASS
#> 2 Frontier ordered by cost/QALY   PASS
#> 3           Reference = max NMB   PASS
#>                                     details
#> 1                  5 strategies classified.
#> 2                                          
#> 3 Reference 't4' has highest NMB ($587429).
```

### What this catches

- A strategy classified as “Dominated” that isn’t actually dominated by
  any frontier strategy
- Sequential ICERs along the frontier that are not monotonically
  increasing (indicates an extended dominance error)
- Reference strategy that doesn’t have the maximum NMB

## 6. Model Output Validation

Runs all strategies at base case and checks that costs, QALYs, trace,
and survival outputs are plausible and internally consistent.

``` r

checks <- validate_model_outputs(m, params)
checks[, c("check", "status", "details")]
#>                                   check status          details
#> 1                        std: cost >= 0   PASS           $4,028
#> 2                        std: QALY >= 0   PASS           5.3372
#> 11                 std: Trace available   PASS           41 x 4
#> 21            std: Non-negative entries   PASS                 
#> 3                    std: Rows sum to 1   PASS Max deviation: 0
#> 4      std: 'D' monotone non-decreasing   PASS                 
#> 5   std: Initial distribution sums to 1   PASS                 
#> 12                        t1: cost >= 0   PASS           $6,528
#> 13                        t1: QALY >= 0   PASS            5.598
#> 14                  t1: Trace available   PASS           41 x 4
#> 22             t1: Non-negative entries   PASS                 
#> 31                    t1: Rows sum to 1   PASS Max deviation: 0
#> 41      t1: 'D' monotone non-decreasing   PASS                 
#> 51   t1: Initial distribution sums to 1   PASS                 
#> 15                        t2: cost >= 0   PASS           $7,833
#> 16                        t2: QALY >= 0   PASS           5.7846
#> 17                  t2: Trace available   PASS           41 x 4
#> 23             t2: Non-negative entries   PASS                 
#> 32                    t2: Rows sum to 1   PASS Max deviation: 0
#> 42      t2: 'D' monotone non-decreasing   PASS                 
#> 52   t2: Initial distribution sums to 1   PASS                 
#> 18                        t3: cost >= 0   PASS           $5,845
#> 19                        t3: QALY >= 0   PASS           5.4922
#> 110                 t3: Trace available   PASS           41 x 4
#> 24             t3: Non-negative entries   PASS                 
#> 33                    t3: Rows sum to 1   PASS Max deviation: 0
#> 43      t3: 'D' monotone non-decreasing   PASS                 
#> 53   t3: Initial distribution sums to 1   PASS                 
#> 111                       t4: cost >= 0   PASS           $8,407
#> 112                       t4: QALY >= 0   PASS           5.9584
#> 113                 t4: Trace available   PASS           41 x 4
#> 25             t4: Non-negative entries   PASS                 
#> 34                    t4: Rows sum to 1   PASS Max deviation: 0
#> 44      t4: 'D' monotone non-decreasing   PASS                 
#> 54   t4: Initial distribution sums to 1   PASS
```

### What this catches

- Negative costs or QALYs
- QALYs exceeding the time horizon (e.g., 15 QALYs in a 10-year model)
- Costs exceeding \$5M per patient (flags for review, not necessarily
  wrong)
- Survival not starting at 1.0
- Survival outside \[0, 1\]
- OS \< PFS at any time point
- Trace rows not summing to 1

## 7. Comprehensive Validation Report

[`generate_validation_report()`](https://carlospiant.github.io/ShinyCEA/reference/generate_validation_report.md)
runs ALL checks and compiles them into a single report with a quality
score.

``` r

report <- generate_validation_report(m)

cat("Model:", report$model_name, "\n")
#> Model: Sick-Sicker (4-state Markov)
cat("Score:", report$score, "/ 100\n\n")
#> Score: 98 / 100
print(report$summary)
#>   Status Count
#> 1   PASS    58
#> 2   WARN     2
#> 3   FAIL     0
#> 4  TOTAL    60
```

### Scoring

| Finding        | Penalty    |
|:---------------|:-----------|
| Each FAIL      | -5 points  |
| Each WARN      | -1 point   |
| PASS           | No penalty |
| Starting score | 100        |

A score of **80+** indicates a model ready for analysis. Below 80,
address the FAILs before proceeding.

### Detailed results

``` r

# Show non-PASS findings
issues <- report$details[report$details$status != "PASS", ]
if (nrow(issues) > 0) {
  issues[, c("category", "check", "status", "details")]
} else {
  cat("No issues found.\n")
}
#>                 category          check status
#> 52 Half-cycle correction  HCC heuristic   WARN
#> 53 Half-cycle correction Recommendation   WARN
#>                                                                                               details
#> 52 QALY ratio (full/half horizon): 1.5139. The check cannot see the model internals; verify manually.
#> 53    Verify half-cycle correction is applied (trapezoidal or life-table). Check model documentation.
```

### Export to Markdown

``` r

generate_validation_report(m, output_file = "validation_report.md")
```

This produces a formatted markdown file with sections for each check
category, suitable for inclusion in an HTA submission appendix or
internal quality documentation.

## Validation Workflow

The recommended workflow for model QA:

    1. Define parameters
       └─→ validate_param_table() + check_probabilities_sum() + check_psa_inputs()

    2. Build model
       └─→ validate_cea_model() (automatic in new_cea_model())

    3. First simulation
       └─→ validate_model_outputs() + check_transition_matrix()

    4. Deterministic analysis
       └─→ check_dominance_logic() + check_discounting()

    5. Before PSA
       └─→ check_psa_inputs() (re-run after parameter edits)

    6. Before publication
       └─→ generate_validation_report() → score >= 80

## Integration with HTA Submissions

The validation report maps to standard HTA requirements:

| ShinyCEA check | AdViSHE domain | ISPOR-SMDM TF |
|:---|:---|:---|
| [`check_transition_matrix()`](https://carlospiant.github.io/ShinyCEA/reference/check_transition_matrix.md) | Internal validity | Siebert et al. 2012 |
| [`check_probabilities_sum()`](https://carlospiant.github.io/ShinyCEA/reference/check_probabilities_sum.md) | Internal validity | Karnon et al. 2012 |
| [`check_discounting()`](https://carlospiant.github.io/ShinyCEA/reference/check_discounting.md) | Internal validity | Weinstein et al. 2003 |
| [`check_psa_inputs()`](https://carlospiant.github.io/ShinyCEA/reference/check_psa_inputs.md) | Uncertainty analysis | Briggs et al. 2012 |
| [`check_dominance_logic()`](https://carlospiant.github.io/ShinyCEA/reference/check_dominance_logic.md) | Internal validity | Caro et al. 2012 |
| [`validate_model_outputs()`](https://carlospiant.github.io/ShinyCEA/reference/validate_model_outputs.md) | Face validity | Eddy et al. 2012 |
| [`generate_validation_report()`](https://carlospiant.github.io/ShinyCEA/reference/generate_validation_report.md) | Cross-validation | Vemer et al. 2016 |

## References

- Eddy, D. M., et al. (2012). Model transparency and validation: a
  report of the ISPOR-SMDM Modeling Good Research Practices Task Force.
  *Medical Decision Making*, 32(5), 733-743.
- Vemer, P., et al. (2016). AdViSHE: A validation-loss assessment tool
  of health-economic models for decision makers and model users.
  *PharmacoEconomics*, 34(4), 349-361.
- Briggs, A. H., et al. (2012). Model parameter estimation and
  uncertainty analysis: a report of the ISPOR-SMDM Modeling Good
  Research Practices Task Force. *Medical Decision Making*, 32(5),
  722-732.
- Siebert, U., et al. (2012). State-transition modeling: a report of the
  ISPOR-SMDM Modeling Good Research Practices Task Force. *Medical
  Decision Making*, 32(5), 690-700.
- Caro, J. J., et al. (2012). Modeling good research practices. *Medical
  Decision Making*, 32(5), 667-677.
