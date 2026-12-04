# Validate a Parameter Table with Detailed Diagnostics

Performs comprehensive validation beyond
[`sanitize_params()`](https://carlospiant.github.io/ShinyCEA/reference/sanitize_params.md):
checks distribution-domain consistency, PSA readiness, bound logic, and
returns a structured diagnostic report.

## Usage

``` r
validate_param_table(df)
```

## Arguments

- df:

  A parameter data.frame.

## Value

A data.frame with columns: parameter, check, status (PASS/WARN/FAIL),
message.

## Examples

``` r
params <- rbind(
  define_param("p_death", 0.05, se = 0.01, distribution = "beta"),
  define_param("c_drug", -500, se = 100, distribution = "gamma")
)
validate_param_table(params)
#>   parameter        check status                                 message
#> 1   (table) unique names   PASS                                        
#> 2   p_death  beta domain   PASS                                        
#> 3    c_drug gamma domain   FAIL Mean = -500 < 0 for gamma distribution.
```
