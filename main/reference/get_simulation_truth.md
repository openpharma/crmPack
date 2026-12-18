# Retrieve the Truth Stored on a Simulation Object

Returns the toxicity truth supplied to
[`simulate()`](https://rdrr.io/r/stats/simulate.html), with its
simulation arguments bound. For hierarchical simulations, this can be a
named list with one function per arm. When the arguments vary across
trials, use `trial` to retrieve a particular trial's truth. Default
summaries and reporting collections require a common truth across
trials. For summaries, you can also supply an explicit common reference
curve. Objects without a stored truth, including objects saved with
older package versions, cause an error; supply truth explicitly when
summarizing these objects.

## Usage

``` r
get_simulation_truth(object, trial = NULL)
```

## Arguments

- object:

  a
  [`GeneralSimulations`](https://docs.crmpack.org/reference/GeneralSimulations-class.md),
  [`ComboSimulations`](https://docs.crmpack.org/reference/ComboSimulations-class.md),
  or
  [`HierarchicalSimulations`](https://docs.crmpack.org/reference/HierarchicalSimulations-class.md)
  object.

- trial:

  Optional one-based trial index. By default, all trials must share the
  same truth arguments.

## Value

The stored truth function or named list of arm-specific functions.

## Examples

``` r
sims <- GeneralSimulations(list(), numeric(), seed = 1L, truth = plogis)
get_simulation_truth(sims)(c(0, 1))
#> [1] 0.5000000 0.7310586
```
