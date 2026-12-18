# Plot Operating Characteristics Across Scenarios

Plot per-dose selection percentages, mean patient counts, or per-trial
patient-count distributions, with a panel for each scenario. Counts
include placebo and unvisited doses (zero patients). Selection
percentages use all trials as their denominator, including trials
without a recommendation, which appear as `None` before the dose values.
No summaries or MCMC are recomputed. Existing single-simulation plotting
methods are unaffected.

## Usage

``` r
# S4 method for class 'SimulationsSummaryList,missing'
plot(
  x,
  y,
  type = c("doseSelected", "nPatients"),
  scenario_labels = NULL,
  scales = c("fixed", "free_x"),
  ncol = NULL,
  axis_text_angle = 45,
  plot_type = c("bar", "boxplot", "violin"),
  ...
)
```

## Arguments

- x:

  A `SimulationsSummaryList`.

- y:

  Unused.

- type:

  `"doseSelected"` (default) or `"nPatients"`.

- scenario_labels:

  Optional named scenario display labels.

- scales:

  `"fixed"` for shared dose axes, or `"free_x"` for each scenario's own
  dose grid. The y-axis is always shared for comparison.

- ncol:

  Optional positive integer number of facet columns.

- axis_text_angle:

  Finite angle for dose-axis labels.

- plot_type:

  For `type = "nPatients"`, `"bar"` shows means (default), while
  `"boxplot"` and `"violin"` show per-trial counts, including zeros for
  unvisited doses. Other values are not supported for dose selection.

- ...:

  Unused.

## Value

A `ggplot` with discrete dose columns faceted by scenario. Its data
retain original scenario names, numeric doses (`NA` for None), and
`value`. Distribution plots also identify each trial in a `trial`
column.
