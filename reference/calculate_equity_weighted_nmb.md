# Calculate Equity-Weighted Net Monetary Benefit

Applies equity weights to subgroup-level QALYs using a social welfare
function. Three weighting schemes are available:

- atkinson:

  Atkinson SWF with inequality aversion parameter epsilon. epsilon=0 is
  utilitarian (standard CEA); as epsilon increases, more weight goes to
  worse-off groups (Cookson et al., 2017).

- proportional:

  Weight inversely proportional to baseline health: worse-off groups get
  higher weight.

- custom:

  User supplies a named numeric vector of weights per subgroup.

## Usage

``` r
calculate_equity_weighted_nmb(
  dcea_result,
  method = c("atkinson", "proportional", "custom"),
  epsilon = 1,
  custom_weights = NULL
)
```

## Arguments

- dcea_result:

  Output from
  [`run_distributional_cea()`](https://carlospiant.github.io/ShinyCEA/reference/run_distributional_cea.md).

- method:

  One of "atkinson", "proportional", or "custom".

- epsilon:

  Inequality aversion parameter for Atkinson (default 1). 0 =
  utilitarian, higher = more equity-focused.

- custom_weights:

  Named numeric vector of equity weights per subgroup (only used when
  method = "custom").

## Value

A data.frame with Strategy, Equity_Weighted_QALY, Equity_Weighted_NMB,
and the standard (unweighted) values for comparison.
