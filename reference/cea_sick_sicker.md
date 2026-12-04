# Sick-Sicker Example Model (4-State Markov)

A classic 4-state cohort Markov model: Healthy -\> Sick -\> Sicker -\>
Death. Includes 5 strategies (std + 4 treatments) with relative risk
modifiers.

## Usage

``` r
cea_sick_sicker()
```

## Value

A `cea_model` object.

## Examples

``` r
model <- cea_sick_sicker()
print(model)
#> CEA Model: Sick-Sicker (4-state Markov) 
#>   Key: sick_sicker 
#>   Strategies: std, t1, t2, t3, t4 
#>   Parameters: 28 
#>   Diagram: (function) 
#>   Study details: 11 field(s) filled
#>   Composites: 4 predefined
#>   Scenarios: 6 predefined
#>   Subgroups: 4 predefined
```
