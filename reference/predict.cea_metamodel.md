# Predict from a CEA Metamodel

Generates predictions across a grid of parameter values. For
one-parameter prediction, a sequence from min to max is used. For two
parameters, a grid of `nsamp^2` points is created.

## Usage

``` r
# S3 method for class 'cea_metamodel'
predict(object, params = NULL, ranges = NULL, nsamp = 100L, ...)
```

## Arguments

- object:

  A `cea_metamodel` from
  [`cea_metamodel()`](https://carlospiant.github.io/ShinyCEA/reference/cea_metamodel.md).

- params:

  Character vector of 1 or 2 parameter names to vary. Others are held at
  their PSA mean. Defaults to the first parameter in the metamodel.

- ranges:

  Optional named list of length-2 numeric vectors giving the range for
  each parameter. Defaults to observed range.

- nsamp:

  Number of points per parameter (default 100).

- ...:

  Ignored.

## Value

A data.frame with columns for each varied parameter, the predicted
outcome per strategy, and a "Strategy" column in long format when a
single parameter is varied.
