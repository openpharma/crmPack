# Summarize the `GeneralSimulations`, Relative to a Given Truth

**\[stable\]**

Summarize simulations relative to a given true dose-toxicity curve.

## Usage

``` r
# S4 method for class 'GeneralSimulations'
summary(object, truth, target = c(0.2, 0.35), ...)
```

## Arguments

- object:

  (`GeneralSimulations`)\
  the object we want to summarize.

- truth:

  (`function`)\
  a function which takes as input a dose (vector) and returns the true
  probability (vector) for toxicity.

- target:

  (`numeric`)\
  the target toxicity interval (default: 20-35%) or a single target
  toxicity rate. For a single rate, the true MTD is the highest dose on
  the dose grid with true toxicity strictly below the target; if no dose
  qualifies, there is no true MTD. Selection success is the proportion
  of all trials selecting that dose.

- ...:

  additional arguments can be supplied here for `truth`.

## Value

An object of class
[`GeneralSimulationsSummary`](https://docs.crmpack.org/reference/GeneralSimulationsSummary-class.md).
