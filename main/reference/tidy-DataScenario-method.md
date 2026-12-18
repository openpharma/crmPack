# Tidy an Evaluated Data Scenario

Counts use observed data; dose list-columns retain numeric components.
No model is refitted. Probabilities are taken only from the selected
rule.

## Usage

``` r
# S4 method for class 'DataScenario'
tidy(
  x,
  probabilities = NULL,
  dose_digits = 3L,
  drug_names = NULL,
  units = NULL,
  separator = " + ",
  ...
)
```

## Arguments

- x:

  A DataScenario.

- probabilities:

  Probability names, or NULL for the intersection available in all
  evaluated arms. Known target_prob/overdose_prob spellings normalize to
  target/overdose. Underdosing is never inferred.

- dose_digits:

  Decimal places in dose labels.

- drug_names, units:

  Optional component display names and units.

- separator:

  Separator between combination components.

- ...:

  Unused.

## Value

A tbl_DataScenario tibble with one row per arm and observed dose; empty
arms have one row with zero counts and unavailable doses.
