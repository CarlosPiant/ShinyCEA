# Define Cost Components for BIA

Creates a structured cost breakdown per strategy, separating drug
acquisition, administration, monitoring, adverse events, and other
costs. This enables detailed budget impact decomposition.

## Usage

``` r
define_cost_components(...)
```

## Arguments

- ...:

  Named lists, one per strategy. Each list should contain named cost
  components (e.g., drug = 5000, admin = 300, monitoring = 200, ae =
  500, other = 100). The total per-patient cost is the sum.

## Value

A `bia_costs` list with per-strategy cost breakdowns.

## Examples

``` r
costs <- define_cost_components(
  std = list(drug = 500, admin = 200, ae = 100),
  new_drug = list(drug = 5000, admin = 300, monitoring = 333, ae = 50)
)
```
