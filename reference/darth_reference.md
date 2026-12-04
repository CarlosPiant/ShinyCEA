# DARTH Coding Framework Reference

Returns a descriptive table of the DARTH Group's recommended naming
conventions, object structures, and coding patterns for
decision-analytic models in R. Based on Alarid-Escudero et al. (2019),
"A Need for Change! A Coding Framework for Improving Transparency in
Decision Modeling", *PharmacoEconomics*, 37(11), 1329-1339.

## Usage

``` r
darth_reference(
  category = c("all", "prefixes", "objects", "functions", "parameters",
    "model_structure"),
  print = TRUE
)
```

## Arguments

- category:

  Optional filter. One of "prefixes", "objects", "functions",
  "parameters", "model_structure", or "all" (default).

- print:

  Logical; if TRUE (default), prints the table formatted for console
  viewing. If FALSE, returns the data.frame silently.

## Value

A data.frame with columns: Category, Convention, Example, Description.
Returned invisibly when print = TRUE.

## Details

The framework standardizes variable naming, function design, and model
structure to improve transparency, reproducibility, and peer review of
health economic models.

## Examples

``` r
# Show all conventions
darth_reference()
#> === DARTH Coding Framework Reference ===
#> Source: Alarid-Escudero et al. (2019), PharmacoEconomics 37:1329-1339
#> 
#> --- Prefixes ---
#>   n_*    n_states, n_cycles, n_strategies      Scalar integer: counts, dimensions
#>   v_*    v_names_states, v_costs, v_utilities  Vector (1D array)
#>   m_*    m_P, m_TR, m_M                        Matrix (2D array)
#>   a_*    a_P, a_TR                             Array (3D+, e.g., time-varying transition matrices)
#>   l_*    l_params_all, l_results               List (heterogeneous container)
#>   df_*   df_psa, df_cea                        Data frame
#>   p_*    p_HD, p_S1S2                          Probability (transition probability)
#>   r_*    r_HD, r_S1D                           Rate (instantaneous hazard rate)
#>   hr_*   hr_S1, hr_S2                          Hazard ratio
#>   rr_*   rr_prog, rr_death                     Relative risk
#>   or_*   or_treatment                          Odds ratio
#>   u_*    u_H, u_S1, u_S2                       Utility (health-state utility value)
#>   du_*   du_AE, du_treatment                   Disutility (decrement to utility)
#>   c_*    c_H, c_S1, c_drug                     Cost (per cycle or per event)
#>   ic_*   ic_direct, ic_indirect                Incremental cost
#>   d_*    d_c, d_e                              Discount rate (for costs d_c, for effects d_e)
#>   wtp_*  wtp                                   Willingness-to-pay threshold
#> 
#> --- Objects ---
#>   v_names_states      c("H", "S1", "S2", "D")                        Character vector of health state names
#>   n_states            length(v_names_states)                         Number of health states
#>   n_cycles            n_cycles <- 40                                 Number of model cycles (time horizon / cycle length)
#>   n_strategies        n_strategies <- 3                              Number of decision alternatives
#>   v_names_strategies  c("SoC", "TrtA", "TrtB")                       Character vector of strategy labels
#>   d_c / d_e           d_c <- 0.03; d_e <- 0.03                       Annual discount rates for costs (d_c) and effects (d_e)
#>   v_dwc / v_dwe       v_dwc <- 1/(1+d_c)^(0:(n_cycles-1))            Discount weight vectors for costs and effects
#>   m_M                 m_M <- matrix(0, nrow=n_cycles+1, ncol=n_states)  Markov trace matrix (rows=cycles, cols=states)
#>   m_P                 m_P <- matrix(0, nrow=n_states, ncol=n_states)  Transition probability matrix (time-homogeneous)
#>   a_P                 a_P <- array(0, dim=c(n_states, n_states, n_cycles))  Time-varying transition probability array (3D)
#>   a_TR                a_TR <- array(0, dim=c(n_cycles+1, n_states, n_strategies))  Markov trace array (one trace per strategy)
#>   l_params_all        l_params_all <- list(p_HD=0.002, ...)          Master parameter list (all model inputs)
#> 
#> --- Functions ---
#>   f_gen_psa()                  f_gen_psa(n_sim, l_params_all)                 Generate PSA input dataset (sample from distributions)
#>   f_update_params()            f_update_params(l_params_all, params_updated)  Update the base-case parameter list with new values
#>   f_decision_model() / f_MM_*  f_MM_SickSicker(l_params_all)                  Core decision-model function: takes params, returns outcomes
#>   f_calculate_ce_out()         f_calculate_ce_out(l_params_all)               Wrapper: runs model + computes costs, QALYs, and CEA table
#>   f_wrapper()                  f_wrapper(l_params_all, wtp)                   Top-level wrapper: runs model + CEA + returns NMB
#> 
#> --- Parameters ---
#>   Transition probabilities  p_HD <- 0.002                        Monthly/annual prob. Prefix p_XY = prob from state X to state Y
#>   Rate-to-probability       p <- 1 - exp(-r * t)                 Convert rate r to probability over time t: p = 1 - exp(-r*t)
#>   Probability-to-rate       r <- -log(1 - p) / t                 Convert probability p over time t to rate: r = -log(1-p)/t
#>   Hazard ratio application  p_trt <- 1 - (1-p_base)^HR           Apply HR to a probability (via rate conversion)
#>   Complement probability    p_stay <- 1 - p_out1 - p_out2        Staying probability = 1 minus all outgoing probabilities
#>   Cost vectors              v_c_states <- c(c_H, c_S1, c_S2, 0)  Per-cycle cost by state (0 for dead)
#>   Utility vectors           v_u_states <- c(u_H, u_S1, u_S2, 0)  Per-cycle utility by state (0 for dead)
#> 
#> --- Model structure ---
#>   Cohort trace computation  m_M[t+1, ] <- m_M[t, ] %*% m_P                 Matrix multiplication: next cycle = current state x transition matrix
#>   Total costs               tc <- m_M[, -1] %*% v_c_states * v_dwc         Trace (excl. cycle 0) x cost vector x discount weights
#>   Total QALYs               te <- m_M[, -1] %*% v_u_states * v_dwe * cycle_length  Trace x utility vector x discount weights x cycle length
#>   Half-cycle correction     tc_hcc <- (head(tc, -1) + tail(tc, -1)) / 2    Trapezoidal: average of consecutive cycle payoffs
#>   CEA table                 df_cea <- calculate_icers(cost=v_tc, effect=v_te, strategies=v_names)  Function from dampack package: identifies dominated strategies
#>   ICER calculation          ICER <- diff(v_tc) / diff(v_te)                Incremental cost / incremental effect along the frontier
#>   NMB                       NMB <- wtp * v_te - v_tc                       Net monetary benefit = WTP * QALYs - Costs
#>   PSA loop                  for(i in 1:n_sim) { l_psa[[i]] <- f_wrapper(df_psa[i,]) }  Outer loop: sample params, run model, store results
#>   Tornado (one-way DSA)     for(p in params) { vary p from low to high, record ICER }  Vary one parameter at a time, hold others at base case
#>   Partitioned survival      PF <- S_pfs; Prog <- S_os - S_pfs; Dead <- 1 - S_os  Area under survival curves defines state occupancy
#>   Weibull S(t)              S(t) = exp(-(t/lambda)^gamma)                  Weibull survivor function with shape gamma, scale lambda
#>   Proportional hazards      S_trt(t) = S_base(t)^HR                        Treatment survival = baseline survival raised to HR power
#> 
#> --- ShinyCEA mapping ---
#>   l_params_all       pars argument in simulate(pars, strategy)  DARTH master param list = ShinyCEA simulate() pars argument
#>   f_MM_*()           simulate = function(pars, strategy) {...}  DARTH model function = ShinyCEA simulate() closure
#>   f_gen_psa()        sample_psa() / sample_param_row()          DARTH PSA generator = ShinyCEA sample_psa() or run_psa()
#>   df_cea             run_deterministic()$table                  DARTH CEA table = ShinyCEA deterministic results table
#>   calculate_icers()  frontier_analysis()                        DARTH dampack ICER function = ShinyCEA frontier_analysis()
#>   f_wrapper()        run_deterministic() / run_psa()            DARTH top-level wrapper = ShinyCEA analysis pipeline
#>   cea_param()        pr() helper in DARTH examples              ShinyCEA parameter row builder = DARTH's tibble row helper
#> 

# Show only naming prefixes
darth_reference("prefixes")
#> === DARTH Coding Framework Reference ===
#> Source: Alarid-Escudero et al. (2019), PharmacoEconomics 37:1329-1339
#> 
#> --- Prefixes ---
#>   n_*    n_states, n_cycles, n_strategies      Scalar integer: counts, dimensions
#>   v_*    v_names_states, v_costs, v_utilities  Vector (1D array)
#>   m_*    m_P, m_TR, m_M                        Matrix (2D array)
#>   a_*    a_P, a_TR                             Array (3D+, e.g., time-varying transition matrices)
#>   l_*    l_params_all, l_results               List (heterogeneous container)
#>   df_*   df_psa, df_cea                        Data frame
#>   p_*    p_HD, p_S1S2                          Probability (transition probability)
#>   r_*    r_HD, r_S1D                           Rate (instantaneous hazard rate)
#>   hr_*   hr_S1, hr_S2                          Hazard ratio
#>   rr_*   rr_prog, rr_death                     Relative risk
#>   or_*   or_treatment                          Odds ratio
#>   u_*    u_H, u_S1, u_S2                       Utility (health-state utility value)
#>   du_*   du_AE, du_treatment                   Disutility (decrement to utility)
#>   c_*    c_H, c_S1, c_drug                     Cost (per cycle or per event)
#>   ic_*   ic_direct, ic_indirect                Incremental cost
#>   d_*    d_c, d_e                              Discount rate (for costs d_c, for effects d_e)
#>   wtp_*  wtp                                   Willingness-to-pay threshold
#> 

# Get as data.frame for programmatic use
df <- darth_reference("all", print = FALSE)
```
