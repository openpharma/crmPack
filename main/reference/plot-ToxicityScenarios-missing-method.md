# Plot True Toxicity Scenarios

Plot True Toxicity Scenarios

## Usage

``` r
# S4 method for class 'ToxicityScenarios,missing'
plot(
  x,
  y,
  ...,
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("regular", "dosegrid")
)
```

## Arguments

- x:

  A `ToxicityScenarios` object.

- y:

  Unused.

- ...:

  Unused.

- dose_scale:

  Dose-axis scale: `"auto"` (linear), `"linear"`, or `"log"`. Log
  scaling requires strictly positive doses.

- axis_ticks:

  Use `"regular"` positions selected by ggplot2 (default) or place ticks
  and grid lines at `"dosegrid"` values.

## Value

A `ggplot` with one curve per scenario and an optional target line
(single probability) or shaded interval. Points identify the supplied
dose grid; lines join those points.
