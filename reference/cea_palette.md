# Get a Named Color Palette

Returns a list of colors for use in CEA plots. Four presets are
available, or users can supply fully custom colors.

## Usage

``` r
cea_palette(name = c("cream", "uw", "classic", "lancet"))
```

## Arguments

- name:

  One of "cream" (the ShinyModels design: navy, teal, orange; the
  default), "uw" (University of Washington), "classic", or "lancet".

## Value

A named list with colors: primary, secondary, accent, light, dark,
frontier, dominated, ext_dominated, and strategies (a vector of 8 colors
for strategy-level plots).
