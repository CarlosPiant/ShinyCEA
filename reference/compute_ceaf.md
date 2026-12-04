# Compute the Cost-Effectiveness Acceptability Frontier (CEAF)

At each willingness-to-pay threshold the CEAF follows the *optimal*
strategy, i.e. the one with the highest expected net monetary benefit
across the PSA iterations, and reports the probability that this
strategy is cost-effective (Barton et al. 2008; Alarid-Escudero et al.
2019, Eq. 2). The optimal strategy is not necessarily the one with the
highest probability of being cost-effective, which is why the CEAF is
overlaid on the CEAC.

## Usage

``` r
compute_ceaf(psa_results, strategies, wtp_max = 2e+05, wtp_step = 5000)
```

## Arguments

- psa_results:

  Data.frame from run_psa()\$results.

- strategies:

  Character vector of strategy names.

- wtp_max:

  Maximum WTP for the grid.

- wtp_step:

  Step size for WTP grid.

## Value

A data.frame with one row per WTP and columns WTP, Strategy (the optimal
strategy at that WTP), ProbCE (its probability of being cost-effective)
and Expected_NMB (its expected net monetary benefit).

## References

Alarid-Escudero F, Enns EA, Kuntz KM, Michaud TL, Jalal H. "Time
Traveling Is Just Too Dangerous" but Some Methods Are Worth Revisiting:
The Advantages of Expected Loss Curves Over Cost-Effectiveness
Acceptability Curves and Frontier. Value Health. 2019;22(5):611-618.

## Examples

``` r
m <- cea_sick_sicker()
set.seed(42)
psa <- run_psa(m, m$default_params(), n_sim = 100)
ceaf <- compute_ceaf(psa$results, m$info()$strategies, wtp_step = 50000)
ceaf
#>      WTP Strategy ProbCE Expected_NMB
#> 1      0      std   1.00    -4109.199
#> 2  50000       t4   0.79   291391.438
#> 3 100000       t4   0.78   591302.732
#> 4 150000       t4   0.77   891214.026
#> 5 200000       t4   0.76  1191125.320
```
