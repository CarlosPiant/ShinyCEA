# Progression-Free / Progressed / Death Example Model (3-State Markov)

A 3-state cohort Markov model: PF -\> Progressed -\> Death. Includes 6
strategies (std + 5 treatments) with hazard ratio modifiers applied to
transition probabilities. Returns both PFS and OS survival curves
derived from the Markov trace.

## Usage

``` r
cea_pf_prog_death()
```

## Value

A `cea_model` object.

## Examples

``` r
model <- cea_pf_prog_death()
print(model)
#> CEA Model: PF -> Progressed -> Death (3-state Markov) 
#>   Key: pf_prog_death 
#>   Strategies: std, t1, t2, t3, t4, t5 
#>   Parameters: 27 
#>   Composites: 3 predefined
#>   Scenarios: 3 predefined
#>   Subgroups: 3 predefined
```
