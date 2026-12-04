# Package index

## Run the app

- [`run_cea_app()`](https://carlospiant.github.io/ShinyCEA/reference/run_cea_app.md)
  : Launch the ShinyCEA Application

## Define a model

- [`new_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/new_cea_model.md)
  : Create a CEA Model
- [`validate_cea_model()`](https://carlospiant.github.io/ShinyCEA/reference/validate_cea_model.md)
  : Validate a CEA Model Object
- [`cea_param()`](https://carlospiant.github.io/ShinyCEA/reference/cea_param.md)
  : Helper to Build a Parameter Row
- [`define_param()`](https://carlospiant.github.io/ShinyCEA/reference/define_param.md)
  : Define a Parameter with Rich Metadata
- [`cea_study()`](https://carlospiant.github.io/ShinyCEA/reference/cea_study.md)
  : Study Details of a Cost-Effectiveness Analysis
- [`cheers_checklist()`](https://carlospiant.github.io/ShinyCEA/reference/cheers_checklist.md)
  : CHEERS 2022 Reporting Checklist for an Analysis
- [`cea_sick_sicker()`](https://carlospiant.github.io/ShinyCEA/reference/cea_sick_sicker.md)
  : Sick-Sicker Example Model (4-State Markov)
- [`cea_pf_prog_death()`](https://carlospiant.github.io/ShinyCEA/reference/cea_pf_prog_death.md)
  : Progression-Free / Progressed / Death Example Model (3-State Markov)
- [`cea_partitioned_survival()`](https://carlospiant.github.io/ShinyCEA/reference/cea_partitioned_survival.md)
  : Partitioned Survival Example Model (Weibull PFS/OS)
- [`cea_microsim()`](https://carlospiant.github.io/ShinyCEA/reference/cea_microsim.md)
  : HIV Treatment Microsimulation Example Model

## Parameters

- [`sanitize_params()`](https://carlospiant.github.io/ShinyCEA/reference/sanitize_params.md)
  : Sanitize a Parameter Table
- [`read_param_csv()`](https://carlospiant.github.io/ShinyCEA/reference/read_param_csv.md)
  : Read a Parameter Table from CSV
- [`validate_param_table()`](https://carlospiant.github.io/ShinyCEA/reference/validate_param_table.md)
  : Validate a Parameter Table with Detailed Diagnostics
- [`sample_param_row()`](https://carlospiant.github.io/ShinyCEA/reference/sample_param_row.md)
  : Sample a Single Parameter Value from Its Distribution
- [`sample_psa()`](https://carlospiant.github.io/ShinyCEA/reference/sample_psa.md)
  : Draw a Full PSA Parameter Matrix
- [`add_correlation()`](https://carlospiant.github.io/ShinyCEA/reference/add_correlation.md)
  : Add Correlation Structure to Parameters
- [`derive_beta()`](https://carlospiant.github.io/ShinyCEA/reference/derive_beta.md)
  : Derive Beta Distribution Parameters
- [`derive_gamma()`](https://carlospiant.github.io/ShinyCEA/reference/derive_gamma.md)
  : Derive Gamma Distribution Parameters
- [`derive_lognormal()`](https://carlospiant.github.io/ShinyCEA/reference/derive_lognormal.md)
  : Derive Log-Normal Parameters from HR and CI

## Analyses

- [`run_deterministic()`](https://carlospiant.github.io/ShinyCEA/reference/run_deterministic.md)
  : Run Deterministic Analysis
- [`run_psa()`](https://carlospiant.github.io/ShinyCEA/reference/run_psa.md)
  : Run Probabilistic Sensitivity Analysis
- [`frontier_analysis()`](https://carlospiant.github.io/ShinyCEA/reference/frontier_analysis.md)
  : Frontier Analysis (Dominance and Extended Dominance)
- [`build_tornado_data()`](https://carlospiant.github.io/ShinyCEA/reference/build_tornado_data.md)
  : Build Tornado Data (One-Way Sensitivity)
- [`twoway_dsa()`](https://carlospiant.github.io/ShinyCEA/reference/twoway_dsa.md)
  : Two-Way Deterministic Sensitivity Analysis
- [`threshold_analysis()`](https://carlospiant.github.io/ShinyCEA/reference/threshold_analysis.md)
  : One-Way Threshold Analysis
- [`compute_ceac()`](https://carlospiant.github.io/ShinyCEA/reference/compute_ceac.md)
  : Compute CEAC from PSA Results
- [`compute_ceaf()`](https://carlospiant.github.io/ShinyCEA/reference/compute_ceaf.md)
  : Compute the Cost-Effectiveness Acceptability Frontier (CEAF)
- [`compute_evpi()`](https://carlospiant.github.io/ShinyCEA/reference/compute_evpi.md)
  : Compute Expected Value of Perfect Information (EVPI)
- [`compute_evppi()`](https://carlospiant.github.io/ShinyCEA/reference/compute_evppi.md)
  : Compute Expected Value of Partial Perfect Information (EVPPI)
- [`compute_expected_loss()`](https://carlospiant.github.io/ShinyCEA/reference/compute_expected_loss.md)
  : Compute Expected Loss by Strategy
- [`build_psa_summary()`](https://carlospiant.github.io/ShinyCEA/reference/build_psa_summary.md)
  : Build PSA Summary Table
- [`cea_metamodel()`](https://carlospiant.github.io/ShinyCEA/reference/cea_metamodel.md)
  : Fit a Regression Metamodel to PSA Output
- [`predict(`*`<cea_metamodel>`*`)`](https://carlospiant.github.io/ShinyCEA/reference/predict.cea_metamodel.md)
  : Predict from a CEA Metamodel
- [`run_scenarios()`](https://carlospiant.github.io/ShinyCEA/reference/run_scenarios.md)
  : Run Multiple Scenarios
- [`summarize_scenarios()`](https://carlospiant.github.io/ShinyCEA/reference/summarize_scenarios.md)
  : Compare Scenarios Summary
- [`run_subgroups()`](https://carlospiant.github.io/ShinyCEA/reference/run_subgroups.md)
  : Run Subgroup Analysis
- [`run_weighted_analysis()`](https://carlospiant.github.io/ShinyCEA/reference/run_weighted_analysis.md)
  : Run Weighted Comparator Analysis
- [`run_distributional_cea()`](https://carlospiant.github.io/ShinyCEA/reference/run_distributional_cea.md)
  : Run Distributional Cost-Effectiveness Analysis
- [`calculate_concentration_index()`](https://carlospiant.github.io/ShinyCEA/reference/calculate_concentration_index.md)
  : Calculate Health Concentration Index
- [`calculate_equity_weighted_nmb()`](https://carlospiant.github.io/ShinyCEA/reference/calculate_equity_weighted_nmb.md)
  : Calculate Equity-Weighted Net Monetary Benefit
- [`equity_frontier()`](https://carlospiant.github.io/ShinyCEA/reference/equity_frontier.md)
  : Plot Equity-Efficiency Frontier
- [`cea_survival_data()`](https://carlospiant.github.io/ShinyCEA/reference/cea_survival_data.md)
  : Survival Curves from a Deterministic Run
- [`cea_trace_data()`](https://carlospiant.github.io/ShinyCEA/reference/cea_trace_data.md)
  : State Occupancy (Cohort Trace) from a Deterministic Run
- [`cea_discount_weights()`](https://carlospiant.github.io/ShinyCEA/reference/cea_discount_weights.md)
  : Compute Discount Weight Vector
- [`cea_discounted_sum()`](https://carlospiant.github.io/ShinyCEA/reference/cea_discounted_sum.md)
  : Apply Discounting to Per-Cycle Payoffs
- [`safe_simulate()`](https://carlospiant.github.io/ShinyCEA/reference/safe_simulate.md)
  : Safe Simulate Wrapper

## Budget impact

- [`run_bia()`](https://carlospiant.github.io/ShinyCEA/reference/run_bia.md)
  : Run Budget Impact Analysis
- [`run_bia_modern()`](https://carlospiant.github.io/ShinyCEA/reference/run_bia_modern.md)
  : Run Modern Budget Impact Analysis
- [`linear_uptake()`](https://carlospiant.github.io/ShinyCEA/reference/linear_uptake.md)
  : Generate Linear Uptake Mix
- [`define_population()`](https://carlospiant.github.io/ShinyCEA/reference/define_population.md)
  : Define Target Population for BIA
- [`define_market_shares()`](https://carlospiant.github.io/ShinyCEA/reference/define_market_shares.md)
  : Define Market Shares for BIA
- [`define_uptake_curve()`](https://carlospiant.github.io/ShinyCEA/reference/define_uptake_curve.md)
  : Define Uptake Curve for BIA
- [`define_cost_components()`](https://carlospiant.github.io/ShinyCEA/reference/define_cost_components.md)
  : Define Cost Components for BIA
- [`scenario_bia()`](https://carlospiant.github.io/ShinyCEA/reference/scenario_bia.md)
  : Run BIA Scenario Comparison

## Plots and palettes

- [`plot_bia()`](https://carlospiant.github.io/ShinyCEA/reference/plot_bia.md)
  : Plot Budget Impact Over Time
- [`plot_bia_waterfall()`](https://carlospiant.github.io/ShinyCEA/reference/plot_bia_waterfall.md)
  : Plot Annual Budget Impact (Waterfall)
- [`plot_budget_impact()`](https://carlospiant.github.io/ShinyCEA/reference/plot_budget_impact.md)
  : Plot Budget Impact with Cost Decomposition
- [`plot_ce_plane()`](https://carlospiant.github.io/ShinyCEA/reference/plot_ce_plane.md)
  : Cost-Effectiveness Plane Plot
- [`plot_ceac()`](https://carlospiant.github.io/ShinyCEA/reference/plot_ceac.md)
  : CEAC Plot
- [`plot_evpi()`](https://carlospiant.github.io/ShinyCEA/reference/plot_evpi.md)
  : Plot EVPI Across WTP Thresholds
- [`plot_evppi()`](https://carlospiant.github.io/ShinyCEA/reference/plot_evppi.md)
  : Plot EVPPI Bar Chart
- [`plot_expected_loss()`](https://carlospiant.github.io/ShinyCEA/reference/plot_expected_loss.md)
  : Plot Expected Loss
- [`plot_frontier()`](https://carlospiant.github.io/ShinyCEA/reference/plot_frontier.md)
  : Cost-Effectiveness Frontier Plot
- [`plot_health_distribution()`](https://carlospiant.github.io/ShinyCEA/reference/plot_health_distribution.md)
  : Plot Health Distribution Across Subgroups
- [`plot_metamodel()`](https://carlospiant.github.io/ShinyCEA/reference/plot_metamodel.md)
  : Plot a One-Way Metamodel Prediction
- [`plot_metamodel_twoway()`](https://carlospiant.github.io/ShinyCEA/reference/plot_metamodel_twoway.md)
  : Plot a Two-Way Metamodel Prediction (Contour/Heatmap)
- [`plot_nmb_by_subgroup()`](https://carlospiant.github.io/ShinyCEA/reference/plot_nmb_by_subgroup.md)
  : Plot NMB by Subgroup
- [`plot_scenario_forest()`](https://carlospiant.github.io/ShinyCEA/reference/plot_scenario_forest.md)
  : Scenario Comparison Forest Plot
- [`plot_subgroup_forest()`](https://carlospiant.github.io/ShinyCEA/reference/plot_subgroup_forest.md)
  : Subgroup Forest Plot
- [`plot_survival()`](https://carlospiant.github.io/ShinyCEA/reference/plot_survival.md)
  : Survival Plot
- [`plot_threshold()`](https://carlospiant.github.io/ShinyCEA/reference/plot_threshold.md)
  : Threshold Analysis Plot
- [`plot_tornado()`](https://carlospiant.github.io/ShinyCEA/reference/plot_tornado.md)
  : Tornado Plot (Color by Bound)
- [`plot_trace()`](https://carlospiant.github.io/ShinyCEA/reference/plot_trace.md)
  : Markov Trace Plot
- [`plot_twoway_dsa()`](https://carlospiant.github.io/ShinyCEA/reference/plot_twoway_dsa.md)
  : Plot Two-Way DSA Heatmap
- [`plot_weighted_comparison()`](https://carlospiant.github.io/ShinyCEA/reference/plot_weighted_comparison.md)
  : Plot Weighted Comparator Results
- [`plot_weighted_pairwise()`](https://carlospiant.github.io/ShinyCEA/reference/plot_weighted_pairwise.md)
  : Plot Pairwise ICER/INB for Weighted Composites
- [`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md)
  : Get a Named Color Palette
- [`cea_palette_custom()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette_custom.md)
  : Create a Custom Color Palette
- [`scale_color_cea()`](https://carlospiant.github.io/ShinyCEA/reference/scale_color_cea.md)
  : ggplot2 Color Scale Using a CEA Palette
- [`scale_fill_cea()`](https://carlospiant.github.io/ShinyCEA/reference/scale_fill_cea.md)
  : ggplot2 Fill Scale Using a CEA Palette
- [`theme_cea()`](https://carlospiant.github.io/ShinyCEA/reference/theme_cea.md)
  : ggplot2 Theme for ShinyCEA Figures

## Validation

- [`check_discounting()`](https://carlospiant.github.io/ShinyCEA/reference/check_discounting.md)
  : Check Discounting Consistency
- [`check_dominance_logic()`](https://carlospiant.github.io/ShinyCEA/reference/check_dominance_logic.md)
  : Check Dominance Logic
- [`check_half_cycle()`](https://carlospiant.github.io/ShinyCEA/reference/check_half_cycle.md)
  : Check Half-Cycle Correction
- [`check_ph_assumption()`](https://carlospiant.github.io/ShinyCEA/reference/check_ph_assumption.md)
  : Check Proportional Hazards Assumption
- [`check_probabilities_sum()`](https://carlospiant.github.io/ShinyCEA/reference/check_probabilities_sum.md)
  : Check Probability Parameters
- [`check_psa_convergence()`](https://carlospiant.github.io/ShinyCEA/reference/check_psa_convergence.md)
  : Check PSA Convergence
- [`check_psa_inputs()`](https://carlospiant.github.io/ShinyCEA/reference/check_psa_inputs.md)
  : Check PSA Input Validity
- [`check_scenario_robustness()`](https://carlospiant.github.io/ShinyCEA/reference/check_scenario_robustness.md)
  : Check Scenario Robustness
- [`check_transition_matrix()`](https://carlospiant.github.io/ShinyCEA/reference/check_transition_matrix.md)
  : Check Transition Matrix Properties
- [`validate_params_and_model()`](https://carlospiant.github.io/ShinyCEA/reference/validate_params_and_model.md)
  : Validate Parameters and Model (Health Checks)
- [`validate_model_outputs()`](https://carlospiant.github.io/ShinyCEA/reference/validate_model_outputs.md)
  : Validate Model Outputs
- [`generate_validation_report()`](https://carlospiant.github.io/ShinyCEA/reference/generate_validation_report.md)
  : Generate Comprehensive Validation Report
- [`darth_reference()`](https://carlospiant.github.io/ShinyCEA/reference/darth_reference.md)
  : DARTH Coding Framework Reference

## Reports and tables

- [`generate_cea_report()`](https://carlospiant.github.io/ShinyCEA/reference/generate_cea_report.md)
  : Generate a CEA Report (Word or PDF)
- [`render_hta_report()`](https://carlospiant.github.io/ShinyCEA/reference/render_hta_report.md)
  : Render Full HTA Report
- [`create_bia_report()`](https://carlospiant.github.io/ShinyCEA/reference/create_bia_report.md)
  : Create BIA Report Section (Quarto)
- [`create_cea_report()`](https://carlospiant.github.io/ShinyCEA/reference/create_cea_report.md)
  : Create CEA Report Section (Quarto)
- [`create_psa_appendix()`](https://carlospiant.github.io/ShinyCEA/reference/create_psa_appendix.md)
  : Create PSA Appendix Section (Quarto)
- [`collect_bia_results()`](https://carlospiant.github.io/ShinyCEA/reference/collect_bia_results.md)
  : Collect BIA Results
- [`collect_cea_results()`](https://carlospiant.github.io/ShinyCEA/reference/collect_cea_results.md)
  : Collect All CEA Deterministic Results
- [`collect_psa_results()`](https://carlospiant.github.io/ShinyCEA/reference/collect_psa_results.md)
  : Collect All PSA Results
- [`table_annual_budget()`](https://carlospiant.github.io/ShinyCEA/reference/table_annual_budget.md)
  : Generate Annual Budget Table
- [`table_base_case()`](https://carlospiant.github.io/ShinyCEA/reference/table_base_case.md)
  : Format Base-Case Results Table
- [`table_incremental()`](https://carlospiant.github.io/ShinyCEA/reference/table_incremental.md)
  : Format Incremental Results Table
- [`table_psa_summary()`](https://carlospiant.github.io/ShinyCEA/reference/table_psa_summary.md)
  : Format PSA Summary Table
- [`cea_table()`](https://carlospiant.github.io/ShinyCEA/reference/cea_table.md)
  : Build CEA Summary Table
