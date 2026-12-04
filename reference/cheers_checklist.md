# CHEERS 2022 Reporting Checklist for an Analysis

Reports, for each of the 28 items of the CHEERS 2022 checklist, whether
the information is available from the model, its study details
([`cea_study()`](https://carlospiant.github.io/ShinyCEA/reference/cea_study.md)),
the parameter table and the analyses that were run.

## Usage

``` r
cheers_checklist(model, study = model$study, params = NULL, analyses = NULL)
```

## Arguments

- model:

  A `cea_model` object.

- study:

  Study details; defaults to those stored in the model.

- params:

  Parameter table; defaults to the model's default parameters. Item 22
  looks at its `source` column.

- analyses:

  Character vector naming the analyses that were run, any of
  `"deterministic"`, `"psa"`, `"scenarios"`, `"subgroups"`, `"equity"`.

## Value

A data frame with one row per item and columns `Item`, `Section`,
`Topic`, `Status` (`"Reported"`, `"Partly"`, `"Not reported"` or
`"Manuscript"`) and `Where` (where the information is, or what is
missing).

## Details

The status says whether information is present, not whether it is
adequate. "Manuscript" marks items that belong to the written report
(title, abstract, discussion) and cannot be supplied by the package.

## References

Husereau D, Drummond M, Augustovski F, et al. Consolidated Health
Economic Evaluation Reporting Standards 2022 (CHEERS 2022) statement.
*Value in Health*. 2022;25(1):3-9.

## Examples

``` r
m <- cea_sick_sicker()
chk <- cheers_checklist(m, analyses = c("deterministic", "psa"))
table(chk$Status)
#> 
#>   Manuscript Not reported       Partly     Reported 
#>            4            9            2           13 
chk[chk$Status == "Not reported", c("Item", "Topic", "Where")]
#>    Item                                            Topic
#> 4     4                    Health economic analysis plan
#> 12   12                          Measurement of outcomes
#> 13   13                            Valuation of outcomes
#> 14   14 Measurement and valuation of resources and costs
#> 18   18                     Characterizing heterogeneity
#> 19   19            Characterizing distributional effects
#> 21   21  Approach to engagement with patients and others
#> 27   27                                Source of funding
#> 28   28                            Conflicts of interest
#>                                                              Where
#> 4                     Study details: Health economic analysis plan
#> 12                          Study details: Measurement of outcomes
#> 13                            Study details: Valuation of outcomes
#> 14 Study details: Measurement and valuation of resources and costs
#> 18                                       Run the subgroup analysis
#> 19                                         Run the equity analysis
#> 21              Study details: Engagement with patients and others
#> 27                                Study details: Source of funding
#> 28                            Study details: Conflicts of interest
```
