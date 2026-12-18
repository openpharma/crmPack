# Summarize the `GeneralSimulations`, Relative to a Given Truth

**\[stable\]**

Summarize simulations relative to a given true dose-toxicity curve.

## Usage

``` r
# S4 method for class 'GeneralSimulations'
summary(
  object,
  truth = get_simulation_truth(object),
  target = c(0.2, 0.35),
  ...
)
```

## Arguments

- object:

  (`GeneralSimulations`)\
  the object we want to summarize.

- truth:

  (`function`)\
  a function which takes as input a dose (vector) and returns the true
  probability (vector) for toxicity. Defaults to the stored simulation
  truth; supply explicitly for older objects.

- target:

  (`numeric`)\
  the target toxicity interval (default: 20-35%) (including both bounds)
  or a single target toxicity rate. For a single rate, the true MTD is
  the highest active dose on the dose grid with true toxicity at or
  below the target; if no dose qualifies, there is no true MTD.
  Selection success is the proportion of all trials selecting that dose
  within numerical tolerance, or making no recommendation when all
  active doses exceed the target. Placebo is excluded for both target
  types.

- ...:

  additional arguments can be supplied here for `truth`.

## Value

An object of class
[`GeneralSimulationsSummary`](https://docs.crmpack.org/reference/GeneralSimulationsSummary-class.md).
