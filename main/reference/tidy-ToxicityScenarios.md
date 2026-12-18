# Tidy True Toxicity Scenarios

Tidy True Toxicity Scenarios

## Usage

``` r
# S4 method for class 'ToxicityScenarios'
tidy(x, ...)
```

## Arguments

- x:

  A `ToxicityScenarios` object.

- ...:

  Unused.

## Value

A `tbl_ToxicityScenarios` tibble with `scenario`, `dose`, and `prob`
columns in scenario and dose-grid order. Probabilities are unrounded.
