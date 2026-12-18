# Summarize `ComboSimulations`

**\[experimental\]**

Summarize two-drug combination simulations.

## Usage

``` r
# S4 method for class 'ComboSimulations'
summary(
  object,
  truth = get_simulation_truth(object),
  target = c(0.2, 0.35),
  ...
)
```

## Arguments

- object:

  (`ComboSimulations`) the object we want to summarize.

- truth:

  (`function`) function mapping a dose combination to a toxicity
  probability. Defaults to the stored simulation truth; supply
  explicitly for older objects. It can accept one argument (length-2
  numeric vector or one-row matrix) or two numeric arguments (`drug1`,
  `drug2`).

- target:

  (`numeric`) inclusive target toxicity interval or an upper limit that
  includes the supplied rate. Trials without a recommendation do not
  count as selecting a combination in target.

- ...:

  additional arguments can be supplied here for `truth`.

## Value

An object of class
[`ComboSimulationsSummary`](https://docs.crmpack.org/reference/ComboSimulationsSummary-class.md).
