# Sanitize a Parameter Table

Ensures required columns exist, coerces types, fixes reversed bounds,
fills missing base values, and de-duplicates names.

## Usage

``` r
sanitize_params(df)
```

## Arguments

- df:

  A data.frame of parameters.

## Value

A list with `df` (sanitized) and `notes` (character vector of actions
taken).
