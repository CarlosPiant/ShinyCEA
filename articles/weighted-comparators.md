# Weighted Comparator Analysis

In many real-world CEA settings, the relevant comparator is not a single
treatment but a **mix of treatments** currently in use. For example,
when a new oncology drug enters the market, it doesn’t replace one
specific drug — it replaces a portfolio of existing options used at
different frequencies. This vignette demonstrates how to define,
evaluate, and compare weighted composites of strategies using ShinyCEA.

## When to Use Weighted Comparators

Weighted comparator analysis is relevant when:

1.  **The current standard of care is heterogeneous.** In clinical
    practice, patients receive a mix of treatments. The relevant
    comparison for a new drug is against this real-world mix, not
    against any single treatment in isolation.

2.  **Formulary or reimbursement decisions.** Payers may want to compare
    a new treatment against the current formulary distribution (e.g.,
    50% generic A + 30% branded B + 20% branded C).

3.  **Treatment protocols combine therapies.** A new protocol might
    specify a different allocation (e.g., 70% new drug + 30% existing
    drug as backup) vs. the current protocol (100% existing drug).

4.  **Market-share-based comparisons.** When the comparator should
    reflect actual market shares rather than an idealized single-drug
    comparison.

This approach follows recommendations from NICE (2022) and CADTH (2017)
for defining mixed comparators in technology appraisals.

## Setup

``` r

library(ShinyCEA)
m <- cea_sick_sicker()
cat("Strategies:", paste(m$info()$strategies, collapse = ", "))
#> Strategies: std, t1, t2, t3, t4
```

The Sick-Sicker model has 5 strategies: `std` (standard of care), and 4
treatments (`t1` through `t4`) with different efficacy and cost
profiles.

## Defining Composites

A composite is a named vector of strategy weights that sum to 1. Each
weight represents the proportion of patients receiving that strategy.

``` r

composites <- list(
  "Current SoC" = c(std = 0.60, t1 = 0.20, t2 = 0.10, t3 = 0.10),
  "New drug alone" = c(t4 = 1.00),
  "New protocol" = c(t4 = 0.70, t2 = 0.30)
)
```

Three composites are defined:

- **Current SoC**: 60% standard + 20% treatment 1 + 10% each of
  treatments 2 and 3. This represents the real-world treatment mix
  before the new drug arrives.
- **New drug alone**: 100% of patients on treatment 4. This represents
  complete displacement of all existing options.
- **New protocol**: 70% treatment 4 + 30% treatment 2 as backup. This
  represents a realistic adoption scenario where some patients remain on
  an existing treatment.

## Running the Analysis

``` r

res <- run_weighted_analysis(m, m$default_params(), composites, wtp = 100000)
```

### Composite Results

The composite results table shows the weighted-average cost, QALY, and
NMB for each composite:

``` r

res$composites
#>        Composite     Cost     QALY      NMB
#> 1    Current SoC 5090.175 5.449576 539867.4
#> 2 New drug alone 8407.318 5.958362 587428.9
#> 3   New protocol 8235.085 5.906219 582386.8
```

### Strategy Contributions

The details table breaks down each composite’s cost and QALYs by the
contributing strategies:

``` r

res$details
#>        Composite Strategy Weight Cost_Weighted QALY_Weighted
#> 1    Current SoC      std    0.6     2416.8509     3.2023052
#> 2    Current SoC       t1    0.2     1305.5496     1.1195980
#> 3    Current SoC       t2    0.1      783.3210     0.5784553
#> 4    Current SoC       t3    0.1      584.4533     0.5492174
#> 5 New drug alone       t4    1.0     8407.3177     5.9583617
#> 6   New protocol       t4    0.7     5885.1224     4.1708532
#> 7   New protocol       t2    0.3     2349.9629     1.7353658
```

## Visualizations

### Cost and QALY Breakdown

Stacked bar charts show how each strategy contributes to the composite’s
total cost and QALYs:

``` r

plot_weighted_comparison(res$details, metric = "Cost")
```

![](weighted-comparators_files/figure-html/cost-plot-1.png)

``` r

plot_weighted_comparison(res$details, metric = "QALY")
```

![](weighted-comparators_files/figure-html/qaly-plot-1.png)

These plots make it immediately visible which strategies drive costs and
which drive health outcomes within each composite.

### Pairwise Comparisons

The pairwise table shows incremental costs, QALYs, ICERs, and INBs
between every pair of composites:

``` r

res$pairwise[, c("Reference", "Comparator", "IncCost", "IncQALY", "ICER", "INB")]
#>        Reference     Comparator    IncCost     IncQALY     ICER        INB
#> 1    Current SoC New drug alone  3317.1429  0.50878579 6519.724  47561.436
#> 2    Current SoC   New protocol  3144.9105  0.45664310 6887.021  42519.400
#> 3 New drug alone    Current SoC -3317.1429 -0.50878579       NA -47561.436
#> 4 New drug alone   New protocol  -172.2324 -0.05214269       NA  -5042.036
#> 5   New protocol    Current SoC -3144.9105 -0.45664310       NA -42519.400
#> 6   New protocol New drug alone   172.2324  0.05214269 3303.098   5042.036
```

### Pairwise Forest Plot

The forest plot visualizes all pairwise comparisons on a single axis:

``` r

plot_weighted_pairwise(res$pairwise, metric = "INB", wtp = 100000)
```

![](weighted-comparators_files/figure-html/forest-inb-1.png)

``` r

plot_weighted_pairwise(res$pairwise, metric = "ICER", wtp = 100000)
```

![](weighted-comparators_files/figure-html/forest-icer-1.png)

## Interpretation

From the results above:

- **New drug alone vs. Current SoC**: The ICER tells us whether
  completely replacing the current treatment mix with the new drug is
  cost-effective.
- **New protocol vs. Current SoC**: The ICER for the 70/30 mix reflects
  a more realistic adoption pattern and may be more relevant for
  decision-makers.
- **New drug alone vs. New protocol**: This comparison tells us whether
  the marginal patients (the 30% who would stay on t2 in the new
  protocol) should also switch to t4.

The INB forest plot makes it easy to see which comparisons favor the new
intervention (positive INB) and by how much.

## Combining with Other Analyses

### Scenarios with Weighted Comparators

Use the scenario manager to test whether the choice of comparator mix
matters:

``` r

# Does the conclusion change if Current SoC is 80% std + 20% t1
# instead of the base 60/20/10/10?
composites_alt <- list(
  "SoC (conservative)" = c(std = 0.80, t1 = 0.20),
  "New drug" = c(t4 = 1)
)
res_alt <- run_weighted_analysis(m, m$default_params(), composites_alt, wtp = 100000)
```

### Budget Impact with Weighted Composites

The BIA tab uses market shares directly — the weighted comparator
analysis tells you *whether* to adopt the new mix; the BIA tells you
*what it costs* to transition the population over time.

## Methodology

The weighted cost and QALY for a composite $`C`$ with $`K`$ strategies
are:

``` math
\text{Cost}_C = \sum_{k=1}^K w_k \cdot C_k, \quad
\text{QALY}_C = \sum_{k=1}^K w_k \cdot Q_k
```

where $`w_k`$ is the weight (market share) and $`C_k`$, $`Q_k`$ are the
per-patient cost and QALY for strategy $`k`$.

The incremental cost-effectiveness of composite $`B`$ vs. composite
$`A`$ is:

``` math
\text{ICER}_{B \text{ vs } A} =
\frac{\text{Cost}_B - \text{Cost}_A}{\text{QALY}_B - \text{QALY}_A}
```

This is equivalent to comparing the weighted-average patient in each
composite, which is the standard approach for mixed comparators in HTA
(Drummond et al., 2015).

## References

- CADTH (2017). *Guidelines for the Economic Evaluation of Health
  Technologies: Canada* (4th ed.).
- Drummond, M. F., et al. (2015). *Methods for the Economic Evaluation
  of Health Care Programmes* (4th ed.). Oxford University Press.
- NICE (2022). *NICE Health Technology Evaluations: The Manual*.
