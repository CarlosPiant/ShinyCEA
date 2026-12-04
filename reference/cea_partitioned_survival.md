# Partitioned Survival Example Model (Weibull PFS/OS)

A partitioned survival model with Weibull PFS and OS curves. Includes 6
strategies (std + 5 treatments) with hazard ratio modifiers.

## Usage

``` r
cea_partitioned_survival()
```

## Value

A `cea_model` object.

## Examples

``` r
model <- cea_partitioned_survival()
print(model)
#> CEA Model: Partitioned Survival (Weibull PFS/OS) 
#>   Key: ps_weibull 
#>   Strategies: std, t1, t2, t3, t4, t5 
#>   Parameters: 28 
#>   Composites: 3 predefined
#>   Scenarios: 5 predefined
#>   Subgroups: 3 predefined
```
