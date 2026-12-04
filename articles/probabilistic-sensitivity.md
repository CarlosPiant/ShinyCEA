# Probabilistic Sensitivity Analysis

This vignette covers probabilistic sensitivity analysis (PSA), including
parameter sampling, the cost-effectiveness plane, the cost-effectiveness
acceptability curve (CEAC), and expected loss curves.

## Why PSA?

Deterministic sensitivity analysis varies one parameter at a time, but
real uncertainty is joint — multiple parameters are uncertain
simultaneously. PSA propagates this joint uncertainty through the model
by sampling all parameters from their distributions and re-running the
model thousands of times (Claxton et al., 2005; Briggs et al., 2006).

Each PSA iteration produces a cost-QALY pair per strategy. The
collection of iterations maps out the joint distribution of incremental
costs and effects.

## Parameter Distributions

ShinyCEA supports 7 distributions for PSA sampling. The choice depends
on the parameter’s domain and the available evidence:

| Distribution | Domain | Typical use | Parameterized from |
|:---|:---|:---|:---|
| Beta | \[0, 1\] | Probabilities, utilities | Mean + 95% CI |
| Gamma | \[0, Inf) | Costs | Mean + 95% CI |
| Log-normal | (0, Inf) | Hazard ratios, relative risks | Mean + 95% CI |
| Normal | (-Inf, Inf) | Treatment effects (unbounded) | Mean + 95% CI |
| Uniform | \[a, b\] | Ranges with no central tendency | Lower, upper |
| Triangular | \[a, b\] | Expert elicitation (mode + bounds) | Lower, mode, upper |
| PERT | \[a, b\] | Smoother than triangular | Lower, mode, upper |

The `mean`, `lower`, and `upper` columns in the parameter table define
the distribution. ShinyCEA uses method-of-moments matching to derive the
shape parameters internally — you don’t need to specify alpha/beta or
shape/rate directly (Briggs et al., 2006, Ch. 4).

## Running PSA

``` r

library(ShinyCEA)
m <- cea_sick_sicker()
set.seed(20250605)
psa <- run_psa(m, m$default_params(), n_sim = 1000)
cat("Iterations used:", psa$used, "| Dropped:", psa$dropped)
#> Iterations used: 1000 | Dropped: 0
```

Dropped iterations are those where the model returned non-finite values
for at least one strategy. A high drop rate indicates parameter ranges
that produce impossible model states.

## Cost-Effectiveness Plane

The CE plane plots incremental costs ($`\Delta C`$) against incremental
QALYs ($`\Delta E`$) for each PSA iteration, relative to the reference
strategy. The WTP threshold appears as a diagonal line — points below it
are cost-effective (Fenwick et al., 2004).

``` r

det <- run_deterministic(m, m$default_params(), wtp = 100000)
ref <- det$ref

inc_list <- lapply(setdiff(m$info()$strategies, ref), function(s) {
  data.frame(
    strategy = s,
    inc_qaly = psa$results[[paste0(s, ".q")]] - psa$results[[paste0(ref, ".q")]],
    inc_cost = psa$results[[paste0(s, ".cost")]] - psa$results[[paste0(ref, ".cost")]]
  )
})
inc_df <- do.call(rbind, inc_list)
plot_ce_plane(inc_df, wtp = 100000)
```

![](probabilistic-sensitivity_files/figure-html/ce-plane-1.png)

Points in the **southeast quadrant** (more effective, less costly)
represent iterations where the intervention dominates. Points in the
**northwest** quadrant represent iterations where the intervention is
dominated.

## PSA Summary Table

``` r

summ <- build_psa_summary(psa$results, m$info()$strategies, wtp = 100000)
summ
#>   Strategy                   Cost                  QALY
#> 1      std  4,000 (2,492 - 5,989) 5.441 (4.361 - 6.444)
#> 2       t1  6,494 (4,573 - 8,715)  5.678 (4.67 - 6.612)
#> 3       t2 7,794 (5,525 - 10,587) 5.848 (4.868 - 6.734)
#> 4       t3  5,837 (3,995 - 7,976)  5.575 (4.525 - 6.54)
#> 5       t4 8,444 (6,095 - 11,458) 6.017 (5.128 - 6.859)
#>                           NMB
#> 1 540,142 (431,694 - 641,345)
#> 2 561,264 (459,698 - 655,337)
#> 3 577,044 (478,792 - 665,208)
#> 4 551,664 (446,342 - 648,844)
#> 5 593,253 (504,111 - 677,706)
```

Each cell shows the mean with 95% credible interval from the PSA
iterations.

## Cost-Effectiveness Acceptability Curve (CEAC)

The CEAC shows, for each WTP threshold, the probability that each
strategy has the highest NMB. It synthesizes the full PSA into a
decision-relevant summary (Fenwick et al., 2004; Lothgren & Zethraeus,
2000).

``` r

ceac <- compute_ceac(psa$results, m$info()$strategies,
                     wtp_max = 200000, wtp_step = 2000)
plot_ceac(ceac)
```

![](probabilistic-sensitivity_files/figure-html/ceac-1.png)

At low WTP, the cheapest strategy tends to be optimal. As WTP increases,
more effective (and costly) strategies become preferred. The crossing
points indicate where the optimal strategy switches.

**Limitation of CEAC:** The probability of being cost-effective does not
account for the *magnitude* of the loss from choosing the wrong
strategy. A strategy can have a 51% probability of being optimal while
the expected loss from choosing it is large. The expected loss curve
addresses this.

## Expected Loss

Expected loss (also called expected opportunity loss) measures, for each
strategy at each WTP, the average monetary loss compared to perfect
information. The optimal strategy is the one that **minimizes expected
loss**, which is equivalent to maximizing expected NMB but also conveys
the magnitude of decision uncertainty (Alarid-Escudero et al., 2019).

``` math
\text{EL}_s(\lambda) = \frac{1}{N} \sum_{i=1}^{N} \left[ \max_j \text{NMB}_{ij}(\lambda) - \text{NMB}_{is}(\lambda) \right]
```

The minimum expected loss across strategies equals the EVPI.

``` r

el <- compute_expected_loss(psa$results, m$info()$strategies,
                            wtp_max = 200000, wtp_step = 2000)
plot_expected_loss(el)
```

![](probabilistic-sensitivity_files/figure-html/expected-loss-1.png)

Compared to the CEAC:

- CEAC shows the *probability* of being optimal (binary: best or not).
- Expected loss shows the *magnitude* of the wrong decision (continuous:
  how much you lose).

When two strategies have similar probability of being optimal (~50/50),
the expected loss reveals which one has a smaller penalty when it’s
wrong.

## PSA Parameter Draws

Inspecting the distributions of parameter draws helps verify that the
sampling is working as intended:

``` r

head(psa$draws[, 1:5], 5)
#>     p_HS_std    p_HD_std p_S1S2_std  p_S1D_std  p_S2D_std
#> 1 0.03551147 0.004106259 0.06424223 0.03071209 0.05579394
#> 2 0.05136278 0.004770805 0.05626099 0.02285638 0.06230766
#> 3 0.03903363 0.008524335 0.07970659 0.02140507 0.05565019
#> 4 0.03203838 0.001579367 0.05759919 0.01358347 0.09407053
#> 5 0.01774095 0.003472669 0.03847877 0.01071551 0.11053899
```

## References

- Alarid-Escudero, F., Enns, E. A., Kuntz, K. M., Michaud, T. L., &
  Jalal, H. (2019). “Time Traveling Is Just Too Dangerous” but some
  methods are worth revisiting: The advantages of expected loss curves
  over cost-effectiveness acceptability curves and frontier. *Value in
  Health*, 22(5), 611-618.
- Briggs, A. H., Claxton, K., & Sculpher, M. J. (2006). *Decision
  Modelling for Health Economic Evaluation*. Oxford University Press.
- Claxton, K., et al. (2005). Probabilistic sensitivity analysis for
  NICE technology assessment. *Health Economics*, 14(4), 339-347.
- Fenwick, E., O’Brien, B. J., & Briggs, A. (2004). Cost-effectiveness
  acceptability curves. *Health Economics*, 13(5), 405-415.
- Lothgren, M., & Zethraeus, N. (2000). Definition, interpretation and
  calculation of cost-effectiveness acceptability curves. *Health
  Economics*, 9(7), 623-630.
