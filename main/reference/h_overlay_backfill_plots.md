# Overlay Simulation Plots by Patient Group

Overlay Simulation Plots by Patient Group

## Usage

``` r
h_overlay_backfill_plots(plots, doses = FALSE, dashed_backfill = FALSE)
```

## Arguments

- plots:

  (`list`)\
  non-backfill and backfill ggplots with matching layers.

- doses:

  (`flag`)\
  whether dose geometries should be placed side by side.

- dashed_backfill:

  (`flag`)\
  whether backfill curves use dashed lines.

## Value

A `ggplot` with a patient-group legend.
