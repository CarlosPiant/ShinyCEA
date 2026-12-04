# Run Probabilistic Sensitivity Analysis

Run Probabilistic Sensitivity Analysis

## Usage

``` r
run_psa(model, params_df, n_sim = 1000, progress_callback = NULL)
```

## Arguments

- model:

  A `cea_model` object.

- params_df:

  Parameter data.frame.

- n_sim:

  Number of PSA iterations.

- progress_callback:

  Optional function(i, n) called each iteration for progress reporting.

## Value

A list with `results` (data.frame of costs/qalys), `draws` (parameter
draws), and `dropped` count.
