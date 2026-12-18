# Construct a Consistent Dose Axis for Probability Curves

Construct a Consistent Dose Axis for Probability Curves

## Usage

``` r
h_prob_dose_axis(
  dose_grid,
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("regular", "dosegrid")
)
```

## Arguments

- dose_grid:

  Numeric dose-grid values.

- dose_scale:

  Dose-axis scale: `"auto"` (linear), `"linear"`, or `"log"`. Log
  scaling requires strictly positive doses.

- axis_ticks:

  Use `"regular"` positions selected by ggplot2 (default) or place ticks
  and grid lines at `"dosegrid"` values.

## Value

A continuous ggplot2 x-axis scale.
