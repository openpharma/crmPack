# Flatten Stopping Results into One Row per Rule

Flatten Stopping Results into One Row per Rule

## Usage

``` r
h_stop_report_entries(stopit_tree, stopping = NULL)
```

## Arguments

- stopit_tree:

  result returned by
  [`stopTrial()`](https://docs.crmpack.org/reference/stopTrial.md).

- stopping:

  the corresponding stopping rule or `NULL` if unknown.

## Value

A data frame with logical `stopped`, character `label`, and character
`rule_class` columns. Unknown rule classes are `NA`.
