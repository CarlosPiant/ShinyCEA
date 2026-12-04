# Distributional CEA and Equity Analysis

Standard CEA reports population-average ICERs, treating all QALYs as
equally valuable regardless of who receives them. **Distributional CEA
(DCEA)** examines how costs and health outcomes are distributed across
socially relevant subgroups, enabling explicit equity-efficiency
trade-off analysis. This is increasingly required by HTA bodies — NICE’s
2022 methods manual includes distributional analysis as a supplementary
assessment, and the WHO-CHOICE framework recommends examining equity
implications.

This vignette covers the theory and practice of DCEA using ShinyCEA’s
equity analysis suite.

## Why Distributional CEA?

Consider two treatments with the same population-average ICER of
\$50,000/QALY:

- **Treatment A** gives equal health gains across all socioeconomic
  groups.
- **Treatment B** gives larger gains to wealthier patients, widening
  health inequality.

Standard CEA cannot distinguish between them. DCEA makes this difference
visible and quantifiable.

| Standard CEA | Distributional CEA |
|:---|:---|
| Average ICER across population | ICER per subgroup |
| Total QALYs gained | Distribution of QALYs across groups |
| One NMB per strategy | Equity-weighted NMB (values gains to worse-off more) |
| Efficiency frontier | Equity-efficiency frontier |

## Defining Subgroups

Subgroups are defined by three elements:

1.  **Parameter overrides** — how the model differs for this group
2.  **Population share** — proportion of the total population (must sum
    to 1)
3.  **Baseline health** — the group’s health without treatment (for
    equity weighting)

``` r

library(ShinyCEA)
m <- cea_sick_sicker()

subgroups <- list(
  "Young, healthy (18-40)" = list(
    overrides = list(p_HS_std = 0.02, p_HD_std = 0.002, u_H = 0.95),
    share = 0.35,
    baseline_qaly = 0.92
  ),
  "Middle-aged (41-65)" = list(
    overrides = list(p_HS_std = 0.05, p_HD_std = 0.005, u_H = 0.85),
    share = 0.40,
    baseline_qaly = 0.78
  ),
  "Elderly, comorbid (65+)" = list(
    overrides = list(p_HS_std = 0.10, p_HD_std = 0.015, u_H = 0.70, u_S1 = 0.55),
    share = 0.25,
    baseline_qaly = 0.55
  )
)
```

## Running DCEA

``` r

dcea <- run_distributional_cea(m, m$default_params(), subgroups, wtp = 100000)
```

### Per-Subgroup Results

``` r

# Show results for two strategies
sub <- dcea$by_subgroup[dcea$by_subgroup$Strategy %in% c("std", "t4"), ]
sub[, c("Subgroup", "Strategy", "Cost", "QALY", "NMB")]
#>                   Subgroup Strategy     Cost     QALY      NMB
#> 1   Young, healthy (18-40)      std 3236.458 6.612108 657974.4
#> 5   Young, healthy (18-40)       t4 8240.662 7.094739 701233.3
#> 6      Middle-aged (41-65)      std 4344.224 4.903274 485983.2
#> 10     Middle-aged (41-65)       t4 8617.855 5.538317 545213.8
#> 11 Elderly, comorbid (65+)      std 4829.306 3.139666 309137.3
#> 15 Elderly, comorbid (65+)       t4 8425.443 3.585208 350095.4
```

### Population-Weighted Averages

``` r

dcea$population
#>   Strategy     Cost     QALY      NMB
#> 1      std 4077.776 5.060464 501968.6
#> 2       t1 6562.951 5.284235 521860.5
#> 3       t2 7864.503 5.446115 536747.0
#> 4       t3 5877.523 5.190417 513164.1
#> 5       t4 8437.735 5.594787 551041.0
```

## Visualizing the Distribution

### NMB by Subgroup

Which groups benefit most from each strategy?

``` r

plot_nmb_by_subgroup(dcea, metric = "NMB")
```

![](distributional-cea_files/figure-html/nmb-plot-1.png)

``` r

plot_nmb_by_subgroup(dcea, metric = "QALY")
```

![](distributional-cea_files/figure-html/qaly-plot-1.png)

### Lorenz Curve of Health Distribution

The Lorenz curve shows the cumulative distribution of QALYs across
subgroups ordered by baseline health. The 45-degree line represents
perfect equality. The area between the curve and the line measures
inequality.

``` r

plot_health_distribution(dcea, strategy = "std")
```

![](distributional-cea_files/figure-html/lorenz-std-1.png)

``` r

plot_health_distribution(dcea, strategy = "t4")
```

![](distributional-cea_files/figure-html/lorenz-t4-1.png)

Compare the two: if treatment 4’s Lorenz curve is closer to the diagonal
than standard’s, it reduces health inequality.

## Concentration Index

The **concentration index** (C) quantifies inequality on a single scale:

``` math
C = \frac{2}{\bar{h}} \sum_g s_g \cdot (R_g - 0.5) \cdot h_g
```

where $`s_g`$ is the population share, $`R_g`$ is the fractional rank
ordered by baseline health, and $`h_g`$ is per-capita QALY.

- **C = 0**: perfectly equal
- **C \< 0**: pro-disadvantaged (QALYs concentrate among worse-off —
  desirable)
- **C \> 0**: pro-advantaged (QALYs concentrate among better-off —
  concerning)

``` r

for (s in c("std", "t4")) {
  ci <- calculate_concentration_index(dcea, strategy = s)
  cat(s, ": C =", round(ci$index, 4), "-", ci$interpretation, "\n")
}
#> std : C = 0.1422 - Pro-advantaged (C = 0.1422): health benefits concentrated among better-off groups. 
#> t4 : C = 0.1287 - Pro-advantaged (C = 0.1287): health benefits concentrated among better-off groups.
```

## Equity Weighting

### Atkinson Social Welfare Function

The Atkinson SWF applies diminishing marginal returns to health: a QALY
gained by a person with low baseline health is valued more than a QALY
gained by a person with high baseline health.

``` math
W = \sum_g s_g \cdot \frac{h_g^{1-\varepsilon}}{1-\varepsilon}
```

The inequality aversion parameter $`\varepsilon`$ controls the
trade-off:

| Epsilon | Interpretation                                    |
|:--------|:--------------------------------------------------|
| 0       | Utilitarian (standard CEA, all QALYs equal)       |
| 0.5     | Mild equity preference                            |
| 1       | Moderate equity preference (log utility)          |
| 2       | Strong equity preference                          |
| 5+      | Near-Rawlsian (almost only the worst-off matters) |

``` r

for (eps in c(0, 1, 5)) {
  ew <- calculate_equity_weighted_nmb(dcea, method = "atkinson", epsilon = eps)
  best <- ew$Strategy[which.max(ew$Equity_Weighted_NMB)]
  cat(sprintf("eps=%.0f: Best strategy = %s (Eq-NMB = $%s)\n",
              eps, best, formatC(round(max(ew$Equity_Weighted_NMB)),
                                  big.mark = ",")))
}
#> eps=0: Best strategy = t4 (Eq-NMB = $5.51e+05)
#> eps=1: Best strategy = t4 (Eq-NMB = $5.234e+05)
#> eps=5: Best strategy = t4 (Eq-NMB = $4.165e+05)
```

Notice how the “best” strategy can change as $`\varepsilon`$ increases —
a strategy that is slightly less efficient but more equitable can become
preferred at higher levels of inequality aversion.

### Proportional Weighting

An alternative to Atkinson: weight inversely proportional to baseline
health.

``` r

ew_prop <- calculate_equity_weighted_nmb(dcea, method = "proportional")
ew_prop[, c("Strategy", "NMB", "Equity_Weighted_NMB")]
#>   Strategy      NMB Equity_Weighted_NMB
#> 1      std 501968.6            475283.3
#> 2       t1 521860.5            494905.8
#> 3       t2 536747.0            509703.7
#> 4       t3 513164.1            486196.7
#> 5       t4 551041.0            523853.9
```

### Custom Weights

Apply user-specified weights directly:

``` r

ew_custom <- calculate_equity_weighted_nmb(
  dcea, method = "custom",
  custom_weights = c("Young, healthy (18-40)" = 0.8,
                     "Middle-aged (41-65)" = 1.0,
                     "Elderly, comorbid (65+)" = 1.5)
)
ew_custom[, c("Strategy", "NMB", "Equity_Weighted_NMB")]
#>   Strategy      NMB Equity_Weighted_NMB
#> 1      std 501968.6            468770.2
#> 2       t1 521860.5            488347.0
#> 3       t2 536747.0            503137.7
#> 4       t3 513164.1            479627.2
#> 5       t4 551041.0            517266.9
```

## Equity-Efficiency Frontier

The equity-efficiency frontier plots strategies on two axes:

- **X-axis**: standard NMB (efficiency, $`\varepsilon`$ = 0)
- **Y-axis**: equity-weighted NMB (high $`\varepsilon`$)

Strategies in the **northeast** are both more efficient AND more
equitable. Strategies in the **interior** represent trade-offs where the
decision depends on the decision-maker’s equity preferences.

``` r

equity_frontier(dcea, epsilon_values = c(0, 0.5, 1, 2, 5))
```

![](distributional-cea_files/figure-html/frontier-1.png)

## Practical Guidance

### Choosing subgroups

Use categories that are:

- **Policy-relevant**: age, sex, race/ethnicity, socioeconomic status,
  disease severity, geographic region
- **Measurable**: must be able to identify patients in each group
- **Parameter-varying**: the model must differ meaningfully across
  groups (different baseline risk, utilities, costs, or treatment
  effects)

### Interpreting results

1.  If the concentration index is similar across strategies, equity is
    not a differentiator for this decision.
2.  If one strategy dominates on both efficiency AND equity, it’s
    clearly preferred.
3.  If there’s a trade-off (one strategy more efficient, another more
    equitable), the Atkinson frontier shows the implicit $`\varepsilon`$
    at which the decision switches.

### Limitations

- DCEA results depend heavily on the chosen subgroups and parameter
  overrides. Sensitivity analysis around these assumptions is important.
- The Atkinson SWF requires specifying $`\varepsilon`$, which is a value
  judgment. There is no “correct” value — present results for a range.
- Baseline health (baseline_qaly) may itself be uncertain. Consider
  varying it in scenario analysis.

## References

- Asaria, M., Griffin, S., & Cookson, R. (2016). Distributional
  cost-effectiveness analysis: A tutorial. *Medical Decision Making*,
  36(1), 8-19.
- Cookson, R., Mirelman, A. J., Griffin, S., et al. (2017). Using
  cost-effectiveness analysis to address health equity concerns. *Value
  in Health*, 20(2), 206-212.
- NICE (2022). *NICE Health Technology Evaluations: The Manual*. Section
  6.4: Distributional considerations.
- O’Donnell, O., van Doorslaer, E., Wagstaff, A., & Lindelow, M. (2008).
  *Analyzing Health Equity Using Household Survey Data*. World Bank.
- Wagstaff, A. (2002). Inequality aversion, health inequalities and
  health achievement. *Journal of Health Economics*, 21(4), 627-641.
