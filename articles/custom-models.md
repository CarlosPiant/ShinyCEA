# Creating Custom CEA Models

ShinyCEA ships with bundled example models (Sick-Sicker, PF-Prog-Death,
Partitioned Survival), but the real power of the package is plugging in
**your own model** with minimal effort. This vignette walks through the
model interface, builds a custom model from scratch, and shows how to
run it through the full analysis pipeline and the Shiny app.

## The Model Contract

Every CEA model in ShinyCEA is a list of three functions, wrapped by
[`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md):

| Function | Returns | Purpose |
|----|----|----|
| `info()` | `list(key, name, strategies)` | Model metadata |
| `params()` | `data.frame` with columns `name`, `mean`, `lower`, `upper`, `base`, `distribution`, `include_psa`, `include_tornado` | Default parameter table |
| `simulate(pars, strategy)` | `list(cost, qaly)` with optional `trace` and `survival` | Run one strategy with given parameters |

That’s it. If your model can produce a cost and a QALY for each strategy
given a named list of parameters, it works with ShinyCEA.

## Step 1: Define the Model

Let’s build a simple 3-state Markov model for a chronic disease with two
treatment arms: **standard of care** and a **new drug**.

``` r

library(ShinyCEA)

my_model <- new_cea_model(

  info = function() {
    list(
      key = "chronic_disease",
      name = "Chronic Disease (3-state Markov)",
      strategies = c("soc", "new_drug")
    )
  },

  params = function() {
    do.call(rbind, list(
      # Structural
      cea_param("n_cycles",      40,   20,    60,
                distribution = "fixed",
                include_psa = FALSE, include_tornado = FALSE),

      # Transition probabilities (per cycle)
      cea_param("p_healthy_sick",  0.05, 0.02,  0.10,
                distribution = "beta"),
      cea_param("p_sick_dead",     0.08, 0.04,  0.15,
                distribution = "beta"),
      cea_param("p_healthy_dead",  0.01, 0.005, 0.02,
                distribution = "beta"),

      # Treatment effect
      cea_param("rr_new_drug",     0.70, 0.50,  0.90,
                distribution = "lognormal"),

      # Utilities
      cea_param("u_healthy",       0.95, 0.85,  1.00,
                distribution = "beta"),
      cea_param("u_sick",          0.60, 0.40,  0.75,
                distribution = "beta"),

      # Costs per cycle
      cea_param("c_healthy",       200,  100,   400,
                distribution = "gamma"),
      cea_param("c_sick",         1500,  800,  2500,
                distribution = "gamma"),
      cea_param("c_new_drug",     500,   300,   800,
                distribution = "gamma")
    ))
  },

  simulate = function(pars, strategy) {
    nc <- as.integer(pars[["n_cycles"]])

    # Base transition probabilities
    p_hs <- pars[["p_healthy_sick"]]
    p_sd <- pars[["p_sick_dead"]]
    p_hd <- pars[["p_healthy_dead"]]

    # New drug reduces progression (Healthy -> Sick)
    if (strategy == "new_drug") {
      p_hs <- p_hs * pars[["rr_new_drug"]]
    }

    # Transition matrix: Healthy, Sick, Dead
    P <- rbind(
      c(max(0, 1 - p_hs - p_hd), p_hs,                p_hd),
      c(0,                        max(0, 1 - p_sd),     p_sd),
      c(0,                        0,                    1)
    )

    # Markov trace
    trace <- matrix(0, nrow = nc + 1, ncol = 3,
                    dimnames = list(NULL, c("Healthy", "Sick", "Dead")))
    trace[1, ] <- c(1, 0, 0)
    for (t in seq_len(nc)) {
      trace[t + 1, ] <- trace[t, ] %*% P
    }

    # Costs and QALYs
    drug_cost <- if (strategy == "new_drug") pars[["c_new_drug"]] else 0
    cost_vec <- c(pars[["c_healthy"]] + drug_cost,
                  pars[["c_sick"]]    + drug_cost,
                  0)
    util_vec <- c(pars[["u_healthy"]], pars[["u_sick"]], 0)

    occ  <- trace[-1, , drop = FALSE]
    cost <- sum(occ %*% cost_vec)
    qaly <- sum(occ %*% util_vec)

    # Survival curve (optional but enables the Survival tab)
    time <- seq(0, nc)
    os   <- 1 - trace[, "Dead"]
    survival <- data.frame(time = time, surv = os, curve = "OS")

    list(cost = cost, qaly = qaly, trace = trace, survival = survival)
  }
)
```

[`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md)
validates everything on creation. If your `info()` is missing a field,
your parameter table lacks a required column, or your
[`simulate()`](https://rdrr.io/r/stats/simulate.html) returns non-finite
values, you get a clear error immediately — not a cryptic crash 500 PSA
iterations later.

``` r

print(my_model)
#> CEA Model: Chronic Disease (3-state Markov) 
#>   Key: chronic_disease 
#>   Strategies: soc, new_drug 
#>   Parameters: 10
```

## Step 2: Run Deterministic Analysis

``` r

det <- run_deterministic(my_model, my_model$default_params(), wtp = 50000)

det$table[, c("Strategy", "Cost", "QALY", "NMB", "ICER_vsRef")]
#>   Strategy     Cost     QALY       NMB ICER_vsRef
#> 2 new_drug 26034.66 21.02508 1025219.5         NA
#> 1      soc 15085.60 18.51712  910770.3         NA
```

The reference strategy is auto-selected as the one with the highest NMB.
You can override this:

``` r

det_pinned <- run_deterministic(my_model, my_model$default_params(),
                                wtp = 50000, ref_strategy = "soc")
det_pinned$ref
#> [1] "soc"
```

## Step 3: Visualize Results

### Frontier Plot

``` r

plot_frontier(det$frontier_status)
```

![](custom-models_files/figure-html/frontier-plot-1.png)

### Tornado Diagram

``` r

params_df <- my_model$default_params()
df_tor <- params_df[params_df$include_tornado &
                      (is.finite(params_df$lower) | is.finite(params_df$upper)), ]

tor <- build_tornado_data(df_tor, det$pars, my_model,
                          ref = "soc", target = "new_drug",
                          metric = "INB", wtp = 50000)

plot_tornado(tor, base_val = unique(tor$base)[1],
             metric_label = "INB (new_drug vs soc)")
```

![](custom-models_files/figure-html/tornado-1.png)

## Step 4: Probabilistic Sensitivity Analysis

``` r

set.seed(20250605)
psa <- run_psa(my_model, my_model$default_params(), n_sim = 500)
cat("Used:", psa$used, "| Dropped:", psa$dropped, "\n")
#> Used: 500 | Dropped: 0
```

### CE Plane

``` r

inc_df <- data.frame(
  strategy  = "new_drug",
  inc_qaly  = psa$results[["new_drug.q"]]    - psa$results[["soc.q"]],
  inc_cost  = psa$results[["new_drug.cost"]]  - psa$results[["soc.cost"]]
)
plot_ce_plane(inc_df, wtp = 50000)
```

![](custom-models_files/figure-html/ce-plane-1.png)

### CEAC

``` r

ceac <- compute_ceac(psa$results, c("soc", "new_drug"),
                     wtp_max = 100000, wtp_step = 2000)
plot_ceac(ceac)
```

![](custom-models_files/figure-html/ceac-1.png)

## Step 5: Survival and Traces

Because our [`simulate()`](https://rdrr.io/r/stats/simulate.html)
returns `trace` and `survival`, the app’s Survival and Traces tabs work
automatically.

``` r

surv_data <- do.call(rbind, lapply(c("soc", "new_drug"), function(s) {
  res <- my_model$simulate(det$pars, s)
  df <- res$survival
  df$strategy <- s
  df
}))
plot_survival(surv_data, curve_name = "OS")
```

![](custom-models_files/figure-html/survival-1.png)

``` r

trace_data <- do.call(rbind, lapply(c("soc", "new_drug"), function(s) {
  res <- my_model$simulate(det$pars, s)
  tr <- res$trace
  time <- seq(0, nrow(tr) - 1)
  d <- as.data.frame(tr)
  d$time <- time
  long <- stats::reshape(d, direction = "long",
                         varying = c("Healthy", "Sick", "Dead"),
                         v.names = "prob", timevar = "state",
                         times = c("Healthy", "Sick", "Dead"),
                         idvar = "time")
  long$strategy <- s
  rownames(long) <- NULL
  long[, c("strategy", "time", "state", "prob")]
}))
plot_trace(trace_data, facet = TRUE)
```

![](custom-models_files/figure-html/traces-1.png)

## Step 6: Value of Information

``` r

evpi <- compute_evpi(psa$results, c("soc", "new_drug"), wtp_max = 100000)
plot_evpi(evpi)
```

![](custom-models_files/figure-html/voi-1.png)

``` r

el <- compute_expected_loss(psa$results, c("soc", "new_drug"), wtp_max = 100000)
plot_expected_loss(el)
```

![](custom-models_files/figure-html/expected-loss-1.png)

## Step 7: Scenario Analysis

``` r

scenarios <- list(
  "Base case" = list(),
  "No discounting" = list(d_cost = 0, d_qaly = 0),
  "High drug cost" = list(c_new_drug = 1000),
  "Low efficacy" = list(rr_new_drug = 0.90)
)
sc <- run_scenarios(my_model, my_model$default_params(), scenarios, wtp = 50000)
sc[, c("Scenario", "Strategy", "Cost", "QALY", "NMB")]
#>          Scenario Strategy     Cost     QALY       NMB
#> 2       Base case new_drug 26034.66 21.02508 1025219.5
#> 1       Base case      soc 15085.60 18.51712  910770.3
#> 21 No discounting new_drug 26034.66 21.02508 1025219.5
#> 11 No discounting      soc 15085.60 18.51712  910770.3
#> 22 High drug cost new_drug 38347.07 21.02508 1012907.1
#> 12 High drug cost      soc 15085.60 18.51712  910770.3
#> 23   Low efficacy new_drug 26267.93 19.27188  937326.3
#> 13   Low efficacy      soc 15085.60 18.51712  910770.3
```

``` r

summarize_scenarios(sc)
#>         Scenario Optimal_Strategy     Cost     QALY       NMB
#> 1      Base case         new_drug 26034.66 21.02508 1025219.5
#> 2 No discounting         new_drug 26034.66 21.02508 1025219.5
#> 3 High drug cost         new_drug 38347.07 21.02508 1012907.1
#> 4   Low efficacy         new_drug 26267.93 19.27188  937326.3
```

## Step 8: Subgroup Analysis

``` r

subgroups <- list(
  "Overall" = list(),
  "High risk" = list(p_event = 0.2),
  "Low risk" = list(p_event = 0.05)
)
sg <- run_subgroups(my_model, my_model$default_params(), subgroups,
                    target = "new_drug", ref = "soc", wtp = 50000)
sg[, c("Subgroup", "IncCost", "IncQALY", "ICER", "INB")]
#>    Subgroup  IncCost  IncQALY     ICER      INB
#> 1   Overall 10949.06 2.507964 4365.715 114449.2
#> 2 High risk 10949.06 2.507964 4365.715 114449.2
#> 3  Low risk 10949.06 2.507964 4365.715 114449.2
```

``` r

plot_subgroup_forest(sg, metric = "ICER", wtp = 50000)
```

![](custom-models_files/figure-html/subgroup-forest-1.png)

## Step 9: Generate a Report

``` r

generate_cea_report(
  output_file = "my_analysis.docx",
  format = "word",
  model = my_model,
  det_result = det,
  psa_result = psa,
  wtp = 50000,
  plots = list(
    frontier = plot_frontier(det$frontier_status),
    tornado  = plot_tornado(tor, unique(tor$base)[1], "INB"),
    ce_plane = plot_ce_plane(inc_df, 50000),
    ceac     = plot_ceac(ceac)
  ),
  psa_summary_df = build_psa_summary(psa$results, c("soc", "new_drug"), wtp = 50000)
)
```

## Step 10: Launch the Shiny App

``` r

# Launch with just your model
run_cea_app(my_model)

# Or combine with bundled examples
run_cea_app(my_model, cea_sick_sicker(), cea_partitioned_survival())
```

The app gives you an interactive environment with editable parameters,
CSV upload/download, all the plots above, health checks, threshold
analysis, and report generation — all powered by the same three
functions you just wrote.

## Documenting the Study and the Model Diagram

Three optional arguments of
[`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md)
carry what a reader needs to interpret the results. The app shows them
(Model Info and Study tabs) and the reports print them.

``` r

my_model <- new_cea_model(
  info = info, params = params, simulate = simulate,
  # Shown on the Model Info tab
  description = "Two-state model comparing a new drug with standard care.",
  # A path to an image, a ggplot, or a function that draws the diagram
  diagram = "figures/model_structure.png",
  # Study details: the context asked for by the CHEERS 2022 checklist
  study = cea_study(
    population = "Adults aged 50 with early disease",
    setting = "United States, outpatient care",
    perspective = "Health-care payer",
    comparators = c(control = "Standard care", treatment = "New drug, 10 mg daily"),
    currency = "USD", price_year = "2024",
    assumptions = c("Constant event risk", "No treatment waning")
  )
)

# Which reporting items are covered, and what is missing
cheers_checklist(my_model, analyses = c("deterministic", "psa"))
```

Record where each parameter value comes from with the `source` and
`note` arguments of
[`cea_param()`](https://carlospiant.github.io/ShinyCEA/reference/cea_param.md):

``` r

cea_param("p_event", 0.1, 0.05, 0.2, distribution = "beta",
          source = "Smith et al. 2020, Table 2", note = "12-month risk")
```

Models built with the ShinyModels package bring all of this with them:
`ShinyModels::as_cea_model(spec)` passes the diagram drawn by
`plot(spec)`, the documentation of the specification and the parameter
sources.

## Tips for Building Models

**Return `trace` when you can.** A Markov trace (matrix with one row per
cycle, one column per state) enables the Traces tab and automatic OS
derivation from the death column.

**Return `survival` for richer output.** A data.frame with `time`,
`surv`, and `curve` columns enables the Survival tab. Use `curve = "OS"`
for overall survival and `curve = "PFS"` for progression-free survival.
The app handles multiple curves.

**Use
[`cea_param()`](https://carlospiant.github.io/ShinyCEA/reference/cea_param.md)
for clean parameter tables.** It ensures the correct column names and
types. The `distribution` field controls PSA sampling:

| Distribution   | When to use                                        |
|----------------|----------------------------------------------------|
| `"beta"`       | Probabilities and utilities (bounded 0–1)          |
| `"gamma"`      | Costs and positive-valued parameters               |
| `"lognormal"`  | Hazard ratios and relative risks                   |
| `"normal"`     | Unbounded continuous parameters                    |
| `"uniform"`    | Parameters with hard bounds, no central tendency   |
| `"triangular"` | Expert-elicited with mode + bounds                 |
| `"pert"`       | Like triangular but smoother (Beta-PERT)           |
| `"fixed"`      | Structural parameters (cycle length, time horizon) |

**Name parameters with prefixes.** Parameters starting with `p_` or `u_`
are auto-clamped to \[0, 1\] during PSA. Parameters starting with `c_`
or `drug` are clamped to \>= 0. This prevents nonsensical draws without
extra code.

**Set `include_psa = FALSE` for structural parameters** like `n_cycles`
or `time_horizon` that shouldn’t vary in PSA.

**Validation happens at construction time.**
[`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md)
calls
[`validate_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/validate_cea_model.md)
automatically, which checks that `info()` has the right fields,
`params()` returns a well-formed table, and
[`simulate()`](https://rdrr.io/r/stats/simulate.html) runs successfully
for the first strategy. Fix errors at definition time, not at analysis
time.
