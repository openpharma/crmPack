# Show the Summary of the Simulations

**\[stable\]**

Display a summary of general simulation results. Means and quantiles
exclude missing values, such as undefined true toxicity when no dose was
selected.

## Usage

``` r
# S4 method for class 'GeneralSimulationsSummary'
show(object)
```

## Arguments

- object:

  (`GeneralSimulationsSummary`)\
  the object we want to print.

## Value

Invisibly returns a data frame of the results with one row and
appropriate column names.
