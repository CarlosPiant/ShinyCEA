# Fit a Regression Metamodel to PSA Output

Fits a metamodel (linear, polynomial, or GAM) that approximates the
relationship between input parameters and an outcome (cost, QALY, NMB,
or NHB) from probabilistic sensitivity analysis draws. The fitted
surface can then be evaluated cheaply with
[`predict.cea_metamodel()`](https://carlospiant.github.io/ShinyCEA/reference/predict.cea_metamodel.md)
instead of re-running the simulation model.

## Usage

``` r
cea_metamodel(
  psa_results,
  psa_draws,
  strategies,
  params = NULL,
  outcome = c("cost", "eff", "nmb", "nhb"),
  wtp = NULL,
  type = c("linear", "poly", "gam"),
  poly_order = 2L,
  gam_k = -1
)
```

## Arguments

- psa_results:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$results.

- psa_draws:

  Data.frame from
  [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)\$draws
  (one row per retained simulation, columns = sampled parameter values).

- strategies:

  Character vector of strategy names.

- params:

  Character vector of parameter names to include. Defaults to all
  columns in `psa_draws`.

- outcome:

  One of "cost", "eff" (QALY), "nmb", or "nhb".

- wtp:

  Willingness-to-pay threshold (required for nmb/nhb).

- type:

  Regression type: "linear", "poly", or "gam".

- poly_order:

  Polynomial degree when `type = "poly"` (default 2).

- gam_k:

  Basis dimension for GAM smooths (default -1 = auto).

## Value

A `cea_metamodel` object (a list with class attribute).

## Examples

``` r
m <- cea_sick_sicker()
set.seed(42)
psa <- run_psa(m, m$default_params(), n_sim = 200)
mm <- cea_metamodel(psa$results, psa$draws, m$info()$strategies,
                    outcome = "nmb", wtp = 100000)
print(mm)
#> CEA Metamodel
#>   Outcome: nmb 
#>   Type: linear 
#>   Parameters: 23 
#>   Strategies: std, t1, t2, t3, t4 
#>   N (PSA draws): 200 
#>   R-squared:
#>      std : 0.9476 
#>      t1 : 0.9536 
#>      t2 : 0.9545 
#>      t3 : 0.9517 
#>      t4 : 0.9585 
#>   WTP: 1e+05 
```
