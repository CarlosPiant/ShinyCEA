# Sample a Single Parameter Value from Its Distribution

Conventions: `mean` is the centre of the distribution and
`lower`/`upper` its 95% interval. For `beta`, `gamma` and `normal` the
interval width sets the variance by moment matching; for `lognormal`
(hazard and risk ratios) `mean` is the point estimate, i.e. the median,
and the interval is read on the log scale, as in
[`derive_lognormal()`](https://carlospiant.github.io/ShinyCEA/reference/derive_lognormal.md).
Draws are restricted only to the domain of the distribution (beta
between 0 and 1; gamma and lognormal non-negative; uniform, triangular
and PERT within their bounds); parameter names play no role. A row whose
lower and upper bounds coincide carries no uncertainty and returns
`base`.

## Usage

``` r
sample_param_row(row)
```

## Arguments

- row:

  A single-row data.frame with columns: distribution, mean, lower,
  upper, base.

## Value

A single numeric draw.
