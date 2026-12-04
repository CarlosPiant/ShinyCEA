# HIV Treatment Microsimulation Example Model

An individual-level (microsimulation) model for a chronic disease
treatment decision. Simulates N patients through 4 health states
(Stable, Progressed, Severe, Dead) with heterogeneous baseline risk,
treatment effects, and patient-level event histories. Demonstrates how
microsimulation models integrate with ShinyCEA's analysis pipeline.

## Usage

``` r
cea_microsim()
```

## Value

A `cea_model` object.

## Details

Unlike cohort models that track proportions, microsimulation tracks each
patient individually, allowing for:

- Patient-level heterogeneity (age, baseline risk)

- History-dependent transitions (time in state)

- Individual event tracking (count of hospitalizations per patient)

## Examples

``` r
model <- cea_microsim()
print(model)
#> CEA Model: Chronic Disease Microsimulation (4-state) 
#>   Key: microsim_chronic 
#>   Strategies: standard, new_treatment 
#>   Parameters: 26 
#>   Scenarios: 6 predefined

# Quick deterministic run (small N for speed)
params <- model$default_params()
params$base[params$name == "n_patients"] <- 500
det <- run_deterministic(model, params, wtp = 50000)
```
