# Read a Parameter Table from CSV

Loads parameters from a CSV file with standardized columns. Validates
the table and fills in missing fields with sensible defaults. The CSV
must have at least a `name` column; all other columns are optional.

## Usage

``` r
read_param_csv(path, derive_shapes = TRUE)
```

## Arguments

- path:

  Path to the CSV file.

- derive_shapes:

  Logical; if TRUE, compute distribution shape parameters for each row.
  Default TRUE.

## Value

A data.frame suitable for use as a model parameter table.

## Examples

``` r
if (FALSE) { # \dontrun{
params <- read_param_csv("parameters.csv")
} # }
```
