# Named Operating-Characteristics Reporting Configurations

Convenience wrappers for comprehensive summaries, recommendation
summaries, trial outcomes and per-dose mean (SD) reporting layouts. Each
wrapper fixes the statistics, labels and grouping for its configuration.
Titles and captions are supplied separately; the underlying reporting
functions retain their own defaults.

## Usage

``` r
report_oc_overview_comprehensive(x, title = NULL, spanner = NULL, ...)

report_oc_overview_recommendation(x, title = NULL, ...)

report_oc_overview_trial_outcomes(x, title = NULL, spanner = NULL, ...)

report_oc_detail_mean_sd(x, title = NULL, ...)
```

## Arguments

- x:

  A
  [`SimulationsSummaryList()`](https://docs.crmpack.org/reference/SimulationsSummaryList-class.md).

- title:

  Optional table title.

- spanner:

  Optional heading spanning result columns.

- ...:

  Additional arguments to
  [`report_oc_overview()`](https://docs.crmpack.org/reference/report_oc_overview.md)
  or
  [`report_oc_detail()`](https://docs.crmpack.org/reference/report_oc_detail.md),
  such as `format`, `scenario_labels`, and `highlight`. Overview
  wrappers also accept `toxicity_scenarios` to include true dose
  toxicity probabilities. Arguments fixed by the chosen configuration
  cannot be supplied again here.

## Value

A `tbl_OCOverview` or `tbl_OCDetail` tibble by default, or the rendered
table when a `format` is supplied via `...`.

## Details

`report_oc_overview_comprehensive()` places statistics in rows, with
stopping-rule labels, dose selection, correct selection, patient counts,
patients above target, escalation cohort counts and per-dose patient/DLT
counts. Count summaries include mean (SD), min/max and 10th/90th
percentiles.

`report_oc_overview_recommendation()` places scenarios in rows, with
recommendation classifications and mean/min/max patient and DLT counts.

`report_oc_overview_trial_outcomes()` places scenarios in rows, with
mean patient/DLT counts and toxicity stopping, correct selection,
maximum sample size without an MTD recommendation, and overestimated MTD
percentages.

`report_oc_detail_mean_sd()` reports per-dose counts with SDs, dose
selection and true toxicity probabilities, with scenarios as row groups.

## See also

[`report_oc_overview()`](https://docs.crmpack.org/reference/report_oc_overview.md),
[`report_oc_detail()`](https://docs.crmpack.org/reference/report_oc_detail.md)
