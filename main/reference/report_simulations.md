# Simulation Reporting Accessors

Extract unformatted operating characteristics without rerunning
simulations. Per-dose summaries include unvisited grid doses, counting
zero patients and DLTs in trials that did not visit a dose. Counts
include placebo observations. Placebo is excluded from target doses.
These accessors support single-agent binary-toxicity simulations;
combination, hierarchical, and ordinal outcomes are not supported.

## Usage

``` r
report_dose_selection(sims)

report_patients_per_dose(sims)

report_dlts_per_dose(sims)

report_sample_size(sims, quantiles = c(0.025, 0.5, 0.975))

report_mtd_classification(sims, target)

report_stop_reasons(sims, stop_categories = NULL)
```

## Arguments

- sims:

  A nonempty
  [`GeneralSimulations`](https://docs.crmpack.org/reference/GeneralSimulations-class.md)
  object with binary
  [`Data`](https://docs.crmpack.org/reference/Data-class.md)
  observations. `report_stop_reasons()` also accepts a simulation
  summary with a matrix `stop_report` slot.

- quantiles:

  Numeric probabilities at which to summarize sample size.

- target:

  Target toxicity probability or increasing length-two interval,
  including both bounds. For a scalar, the correct MTD is the highest
  active grid dose with true DLT probability at or below target.
  Recommendations matching that dose within numerical tolerance count as
  correct. Lower doses are underestimated and higher doses
  overestimated. If all active doses exceed target, every dose is
  overestimated and no recommendation is correct. If all qualify, the
  highest active dose is correct.

- stop_categories:

  Optional named list mapping category names to stopping rule report
  labels or one-based column positions. A label matches every column
  with that label. Categories count trials where any mapped rule fired,
  rather than adding percentages. Unmapped labels remain as individual
  rows. With `NULL`, use class-based PMDA-style defaults: `Toxicity` for
  `StoppingLowestDoseHSRBeta`, `Max patients` for `StoppingMinPatients`
  and `StoppingMinCohorts`, and `Other` for other bundled rules.
  Missing-dose, composite and wrapper rules are `Other`: their class
  alone does not prove toxicity. Unknown classes and legacy reports
  without metadata retain their labels. When no report labels are
  available, rule class names are used as fallback labels.
  [`list()`](https://rdrr.io/r/base/list.html) requests individual
  rules. These are rule activations, not mutually exclusive causes of
  termination; minimum-size rules may also be gates inside composite
  rules. Set stopping rules' `report_label`s to obtain readable output.
  Repeated individual labels receive unique display names in column
  order.

## Value

A tibble, depending on the accessor called:

- Dose selection has `dose` (`NA` for no recommendation), `n`, and
  `percent`; its denominator includes all trials.

- Per-dose patient summaries have `dose`, `mean`, `sd`, `min`, `max`;
  DLT summaries have `dose`, `mean`, `sd`. Sample size has `mean`, `sd`,
  `min`, `max` and quantile columns named `q<percent>`. SD is `NA` for
  one trial.

- Stop reasons have `label`, `rule_class`, `n`, `percent`; overlapping
  rules or categories need not sum to 100. Missing stop outcomes
  propagate.

- MTD classification has `classification`, `n`, `percent`, with
  categories `correct`, `overestimated`, `underestimated`, `none`. Only
  missing final recommendations count as `none`. For scalar targets with
  all active doses above target, these also count as `correct`, so the
  categories overlap. Percentages always use all trials as their
  denominator.

## Examples

``` r
sims <- GeneralSimulations(
  data = list(Data(x = c(1, 1), y = c(0, 1), doseGrid = 1:3)),
  doses = 2, seed = 1L, truth = function(dose) dose / 10
)
#> Used default patient IDs!
#> Used best guess cohort indices!
report_dose_selection(sims)
#> # A tibble: 4 × 3
#>    dose     n percent
#>   <dbl> <int>   <dbl>
#> 1     1     0       0
#> 2     2     1     100
#> 3     3     0       0
#> 4    NA     0       0
report_patients_per_dose(sims)
#> # A tibble: 3 × 5
#>    dose  mean    sd   min   max
#>   <dbl> <dbl> <dbl> <int> <int>
#> 1     1     2    NA     2     2
#> 2     2     0    NA     0     0
#> 3     3     0    NA     0     0
report_dlts_per_dose(sims)
#> # A tibble: 3 × 3
#>    dose  mean    sd
#>   <dbl> <dbl> <dbl>
#> 1     1     1    NA
#> 2     2     0    NA
#> 3     3     0    NA
report_sample_size(sims)
#> # A tibble: 1 × 7
#>    mean    sd   min   max  q2.5   q50 q97.5
#>   <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1     2    NA     2     2     2     2     2
report_mtd_classification(sims, target = c(0.2, 0.35))
#> # A tibble: 4 × 3
#>   classification     n percent
#>   <chr>          <int>   <dbl>
#> 1 correct            1     100
#> 2 overestimated      0       0
#> 3 underestimated     0       0
#> 4 none               0       0
```
