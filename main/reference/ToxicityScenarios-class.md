# True Toxicity Scenarios

A container for assumed true dose-toxicity curves used in simulations.
Functions must accept a numeric dose vector and return one finite
probability per dose. They should be deterministic; validation evaluates
each function. Combination dose grids are not supported.

## Usage

``` r
ToxicityScenarios(scenarios, dose_grid, target = NULL)

.DefaultToxicityScenarios()
```

## Arguments

- scenarios:

  Named list of vectorized truth functions.

- dose_grid:

  Finite, non-negative, strictly increasing numeric dose grid.

- target:

  Optional target toxicity probability, increasing length-two interval,
  or `NULL`.

## Value

A `ToxicityScenarios` object.

## Slots

- `scenarios`:

  Named list of vectorized truth functions.

- `dose_grid`:

  Finite, non-negative, strictly increasing numeric dose grid.

- `target`:

  Optional target probability or interval, stored as an empty numeric
  vector when absent.

## Note

Typically, end users will not use `.DefaultToxicityScenarios()`
directly.

## Examples

``` r
truths <- ToxicityScenarios(
  scenarios = list(Low = function(dose) dose / 100,
                   High = function(dose) dose / 50),
  dose_grid = c(5, 10, 20), target = c(0.2, 0.35)
)
tidy(truths)
#> # A tibble: 6 × 3
#>   scenario  dose  prob
#>   <chr>    <dbl> <dbl>
#> 1 Low          5  0.05
#> 2 Low         10  0.1 
#> 3 Low         20  0.2 
#> 4 High         5  0.1 
#> 5 High        10  0.2 
#> 6 High        20  0.4 
plot(truths)

report_table(truths, format = "kable", digits = 2)
#> 
#> 
#> |Scenario | Dose 5| Dose 10| Dose 20|
#> |:--------|------:|-------:|-------:|
#> |Low      |   0.05|    0.10|    0.20|
#> |High     |   0.10|    0.20|    0.40|
```
