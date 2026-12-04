# Create a Custom Color Palette

Build a palette from user-specified colors. Any omitted colors fall back
to the "classic" preset.

## Usage

``` r
cea_palette_custom(
  strategies,
  frontier = "#2C3E50",
  dominated = "#E74C3C",
  ext_dominated = "#F39C12"
)
```

## Arguments

- strategies:

  Character vector of hex colors for strategies (min 2).

- frontier:

  Hex color for frontier points/lines.

- dominated:

  Hex color for dominated strategies.

- ext_dominated:

  Hex color for extendedly dominated strategies.

## Value

A named list matching
[`cea_palette()`](https://carlospiant.github.io/ShinyCEA/reference/cea_palette.md)
structure.
