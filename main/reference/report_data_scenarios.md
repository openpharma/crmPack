# Report Evaluated Hypothetical Data Scenarios

Bind evaluated scenarios without rerunning MCMC. Raw probabilities and
proposed doses remain available after stopping; rendered tables show
only "Stop" and suppress proposed-dose probabilities for stopped arms.
Full stopping messages remain available in the `stop_reason` column of
the unrounded tibble.

## Usage

``` r
report_data_scenarios(
  x,
  probabilities = NULL,
  probability_labels = NULL,
  format = c("tibble", "gt", "kable"),
  ...,
  digits = 3L,
  column_labels = NULL
)
```

## Arguments

- x:

  A DataScenario or a uniquely named nonempty list of them.

- probabilities:

  Probability names, or NULL to use those shared by all evaluated arms
  and scenarios.

- probability_labels:

  Named display labels for probability columns.

- format:

  Output format; defaults to an unrounded tibble.

- ...:

  Arguments to [`tidy()`](https://docs.crmpack.org/reference/tidy.md)
  (dose display options).

- digits:

  Probability decimal places for rendering.

- column_labels:

  Named display labels for rendered columns.

## Value

A tbl_DataScenarios tibble, knitr_kable, or gt_tbl.
