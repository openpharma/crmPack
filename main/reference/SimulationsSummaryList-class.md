# Cached Summaries Across Simulation Scenarios

Collect single-agent binary-toxicity simulations and compute each
summary once, using the truth stored on that simulation. Combination,
hierarchical, pseudo and dual-endpoint simulations are not supported.
Scenarios may use different dose grids. Counts include placebo
observations.

## Usage

``` r
SimulationsSummaryList(..., target = c(0.2, 0.35), stop_categories = NULL)

.DefaultSimulationsSummaryList()
```

## Arguments

- ...:

  Uniquely named simulation objects, or one named list of objects.

- target:

  Shared target toxicity probability or increasing length-two interval.
  See
  [`report_mtd_classification()`](https://docs.crmpack.org/reference/report_simulations.md)
  for scalar-target classification.

- stop_categories:

  Named list mapping categories to report labels or one-based
  stop-report column positions, shared across scenarios. `NULL` keeps
  provided report labels, falling back to class-based defaults only when
  no labels are available. Explicit mappings must reference labels or
  positions present in every scenario.

## Value

A `SimulationsSummaryList` object.

## Slots

- `simulations`:

  Named list of original simulation objects.

- `summaries`:

  Named list of cached per-scenario summary objects.

- `target`:

  Shared target toxicity probability or increasing length-two interval.
  See
  [`report_mtd_classification()`](https://docs.crmpack.org/reference/report_simulations.md)
  for scalar-target classification.

- `stop_categories`:

  Named list of resolved stopping-category mappings, one per scenario.
  Rules without class metadata remain individual labels.

## Note

Typically, end users will not use `.DefaultSimulationsSummaryList()`
directly.

## Examples

``` r
sims <- GeneralSimulations(
  data = list(Data(x = c(1, 1), y = c(0, 1), doseGrid = 1:3),
              Data(x = c(1, 2), y = c(0, 0), doseGrid = 1:3)),
  doses = c(2, 3), seed = 1L, truth = function(dose) dose / 10
)
#> Used default patient IDs!
#> Used best guess cohort indices!
#> Used default patient IDs!
#> Used best guess cohort indices!
scenarios <- SimulationsSummaryList(Low = sims, target = c(0.2, 0.35))
scenarios@summaries$Low@n_obs
#> [1] 2 2
registry <- oc_stat_registry(scenarios)
registry$n_pat_mean$fun(sims, scenarios@summaries$Low, "Low")
#> [1] 2
```
