# Plot `GeneralSimulations`

**\[stable\]**

Summarize the simulations with plots.

This plot method can be applied to
[`GeneralSimulations`](https://docs.crmpack.org/reference/GeneralSimulations-class.md)
objects in order to summarize them graphically. Possible `type`s of
plots at the moment are:

- trajectory:

  Summary of the trajectory of the simulated trials

- dosesTried:

  Average proportions of the doses tested in patients

- trialsurvival:

  Percentage of simulated trials reaching at least each patient number,
  shown as a step curve from 0 to 100 percent

All three components are shown by default. Select any subset with
`type`. When both patient-based components are selected, `trialsurvival`
is placed below `trajectory`, with aligned patient axes. `dosesTried` is
placed to the right when selected alongside another component. Placebo
patients are excluded from the patient counts for both `trajectory` and
`trialsurvival`.

## Usage

``` r
# S4 method for class 'GeneralSimulations,missing'
plot(
  x,
  y,
  type = c("trajectory", "dosesTried", "trialsurvival"),
  prob_plot_type = c("lollipop", "bar"),
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("dosegrid", "regular"),
  patient_scale = NULL,
  trajectory_style = c("diagonal", "step", "intervals"),
  include_backfill = c("pooled", "no", "separate", "separate-number"),
  ...
)
```

## Arguments

- x:

  (`GeneralSimulations`)\
  the object we want to plot from.

- y:

  (`missing`)\
  not used.

- type:

  (`character`)\
  the type of plots you want to obtain.

- prob_plot_type:

  (`string`)\
  for the doses tried plot, use a `"lollipop"` (default) or `"bar"`
  geometry.

- dose_scale:

  (`string`)\
  for dose axes, use `"auto"` (default), `"linear"`, or `"log"`.
  Automatic scaling is linear except when equal-width bars would
  overlap, in which case the doses tried x-axis uses log10. The
  trajectory y-axis uses log10 only when explicitly requested. Log
  scaling requires all doses to be strictly positive.

- axis_ticks:

  (`string`)\
  place dose-axis ticks at each dose-grid value (`"dosegrid"`, the
  default) or at regular positions selected by `ggplot2` (`"regular"`).
  This controls the trajectory y-axis and doses tried x-axis.

- patient_scale:

  (`numeric` or `NULL`)\
  patient positions for the trajectory and trial-survival x-axis ticks.
  By default, observed cumulative active-treatment cohort sizes are
  used. In `include_backfill = "separate"`, these are the original IDs
  at the ends of the selected groups' cohorts. A single supplied value
  is an equally spaced interval (for example, `3` selects 3, 6, 9, ...);
  a vector supplies the exact positions. These positions also select
  statistics for the `"diagonal"` and `"intervals"` trajectory styles.
  The `"step"` style uses every patient position. Survival calculations
  are unaffected by this argument. Positions refer to original IDs in
  `"separate"` and within-group patient numbers in `"separate-number"`.

- trajectory_style:

  (`string`)\
  how to display the trajectory: `"diagonal"` (default) draws straight
  ribbons between the patient positions selected by `patient_scale`;
  `"step"` draws stepped ribbons using statistics at every patient
  number; `"intervals"` draws a thin minimum-to-maximum line, a thick
  interquartile-range line, and a median point at each selected patient
  position. By default, intervals are shown only at observed cumulative
  active-treatment cohort sizes, rather than at every integer patient
  number. All styles summarize observed doses at the corresponding
  patient position; trials without a patient in that group at that
  position do not contribute.

- include_backfill:

  (`string`)\
  how to handle backfill patients: `"pooled"` (default) includes them
  with non-backfill patients; `"no"` excludes them; `"separate"`
  overlays the two groups using original patient IDs;
  `"separate-number"` overlays them using patient numbers starting at 1
  within each group in each trial. See Details for the group summaries.

- ...:

  additional arguments without method dispatch.

## Value

A single `ggplot` object if a single plot is asked for, otherwise a
`gtable` object.

## Details

Both separate modes use blue for non-backfill patients and orange for
backfill patients, with a patient-group legend. Backfill trajectory and
survival curves are dashed in `"separate-number"`. The dose-proportion
panel is identical for both modes: each group's proportions use its own
total patient count across all trials. Placebo patients are included in
dose proportions, but excluded from trajectories and trial survival.

In `"separate"`, trajectories retain the original patient IDs, including
gaps from placebo or the other group. IDs must be positive integers and
represent enrollment order for this interpretation. IDs indicate
enrollment order, not elapsed time. In `"separate-number"`,
active-treatment patients are numbered from 1 within each group and
trial, in stored observation order. Default trajectory summaries are
drawn at cohort endpoints, so the first displayed point can be later
than the first patient; use `patient_scale = 1` to display every
observed patient position.

Each separate trial-survival curve conditions on trials enrolling at
least one active-treatment patient in that group. It starts at the
group's earliest observed position and 100 percent, then shows the
proportion whose last patient position in that group is at least the
displayed position. For `"separate"`, trials with later group enrollment
are included in this fixed denominator from the beginning of the curve.
For `"separate-number"`, each curve starts at 1. Trials without patients
in a group do not contribute to that group's survival denominator; an
entirely empty group has no trajectory or survival curve. In `"pooled"`
and `"no"`, trial survival uses all trials as its denominator.

Trajectory ribbons show the full range (lighter) and interquartile range
(darker), with median lines. The `"intervals"` style uses a thin
full-range line, thick interquartile-range line, and median point. Group
summaries at a position use only trials with a patient from that group
at that position.

## Examples

``` r
# nolint start

## obtain the plot for the simulation results
## If only DLE responses are considered in the simulations

## Specified your simulations when no DLE samples are used
## Define your data set first using an empty data set
## with dose levels from 25 to 300 with increments 25
data <- Data(doseGrid = seq(25, 300, 25))

## Specified the model of 'ModelTox' class eg 'LogisticIndepBeta' class model
model <- LogisticIndepBeta(
  binDLE = c(1.05, 1.8),
  DLEweights = c(3, 3),
  DLEdose = c(25, 300),
  data = data
)
## Then the escalation rule
tdNextBest <- NextBestTD(
  prob_target_drt = 0.35,
  prob_target_eot = 0.3
)

## The cohort size, size of 3 subjects
mySize <- CohortSizeConst(size = 3)
## Deifne the increments for the dose-escalation process
## The maximum increase of 200% for doses up to the maximum of the dose specified in the doseGrid
## The maximum increase of 200% for dose above the maximum of the dose specified in the doseGrid
## This is to specified a maximum of 3-fold restriction in dose-esclation
myIncrements <- IncrementsRelative(
  intervals = c(min(data@doseGrid), max(data@doseGrid)),
  increments = c(2, 2)
)
## Specified the stopping rule e.g stop when the maximum sample size of 12 patients has been reached
myStopping <- StoppingMinPatients(nPatients = 12) | StoppingMissingDose()
## Now specified the design with all the above information and starting with a dose of 25
design <- TDDesign(
  model = model,
  nextBest = tdNextBest,
  stopping = myStopping,
  increments = myIncrements,
  cohort_size = mySize,
  data = data,
  startingDose = 25
)

## Specify the truth of the DLE responses
myTruth <- probFunction(model, phi1 = -53.66584, phi2 = 10.50499)

## Then specified the simulations and generate the trial
## For illustration purpose only 1 simulation is produced (nsim=1).
## The simulations
mySim <- simulate(
  design,
  args = NULL,
  truth = myTruth,
  nsim = 1,
  seed = 819,
  parallel = FALSE
)


## Plot all three components: trajectory, trial survival, and doses tried.
print(plot(mySim))


## Show trial survival alone, or below the trajectory.
print(plot(mySim, type = "trialsurvival"))

print(plot(mySim, type = c("trajectory", "trialsurvival")))


## Compare stepped ribbons and intervals at observed cohort boundaries.
print(plot(mySim, type = "trajectory", trajectory_style = "step"))

print(plot(mySim, type = "trajectory", trajectory_style = "intervals"))



## If DLE samples are involved
## The escalation rule
tdNextBest <- NextBestTDsamples(
  prob_target_drt = 0.35,
  prob_target_eot = 0.3,
  derive = function(samples) {
    as.numeric(quantile(samples, probs = 0.3))
  }
)
## specify the design
design <- TDsamplesDesign(
  model = model,
  nextBest = tdNextBest,
  stopping = myStopping,
  increments = myIncrements,
  cohort_size = mySize,
  data = data,
  startingDose = 25
)
## options for MCMC
## The simulations
## For illustration purpose only 1 simulation is produced (nsim=1).
# mySim <- simulate(design,
#                   args=NULL,
#                   truth=myTruth,
#                   nsim=1,
#                   seed=819,
#                   mcmcOptions=options,
#                   parallel=FALSE)
#
# ##plot the simulations
# print(plot(mySim))
#

# nolint end
## Illustrative trials with backfill patients; no new simulation is needed.
backfill_sims <- GeneralSimulations(
  data = list(
    Data(
      x = c(1, 1, 2, 2, 1, 1, 4, 4, 2, 2),
      y = rep(0, 10),
      ID = 1:10,
      cohort = rep(1:5, each = 2),
      backfilled = rep(c(FALSE, FALSE, TRUE, FALSE, TRUE), each = 2),
      doseGrid = c(1, 2, 4)
    ),
    Data(
      x = c(1, 1, 2, 2, 1, 1),
      y = rep(0, 6),
      ID = 1:6,
      cohort = rep(1:3, each = 2),
      backfilled = rep(c(FALSE, FALSE, TRUE), each = 2),
      doseGrid = c(1, 2, 4)
    ),
    Data(
      x = c(1, 1, 2, 2),
      y = rep(0, 4),
      ID = 1:4,
      cohort = rep(1:2, each = 2),
      doseGrid = c(1, 2, 4)
    )
  ),
  doses = c(4, 2, 2),
  seed = 299L
)

## Pool all patients (the default), or exclude backfill patients.
print(plot(backfill_sims, include_backfill = "pooled"))

print(plot(backfill_sims, include_backfill = "no"))


## Preserve original IDs: backfill starts at ID 5, rather than patient 1.
## Show every observed position, instead of only cohort endpoints.
print(plot(backfill_sims, include_backfill = "separate", patient_scale = 1))


## Alternatively, count patients from 1 within each group. Backfill curves
## are dashed so overlapping blue and orange curves remain distinguishable.
print(plot(
  backfill_sims,
  include_backfill = "separate-number",
  patient_scale = 1
))


## Separate survival curves condition on enrollment in each group. Here the
## backfill denominator is two trials, because the third has no backfill.
## With original IDs, the orange curve starts at ID 5 and 100%, dropping to
## 50% at ID 7. With group numbering, it starts at 1 and drops to 50% at 3.
print(plot(
  backfill_sims,
  type = "trialsurvival",
  include_backfill = "separate"
))
```
