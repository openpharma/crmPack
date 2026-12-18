# Report Operating Characteristics by Dose

Assemble per-dose statistics using the registry and cached scenario
summaries. Tables have scenarios as row groups, statistics as rows, and
doses as columns. Dose cells include zero counts for unvisited doses;
doses absent from a scenario's grid and inapplicable summary cells
remain missing.

## Usage

``` r
report_oc_detail(
  x,
  stats = c("n_dlt_per_dose", "n_pat_per_dose", "prop_selected", "true_prob"),
  sd = FALSE,
  sum_column = TRUE,
  stop_columns = TRUE,
  format = c("tibble", "gt", "kable"),
  labels = NULL,
  scenario_labels = NULL,
  column_labels = NULL,
  title = NULL,
  highlight = NULL,
  ...
)
```

## Arguments

- x:

  A `SimulationsSummaryList`.

- stats:

  Nonempty character vector or list mixing `OCStat` objects and built-in
  names: `n_dlt_per_dose`, `n_pat_per_dose`, `prop_selected` (or
  `dose_selection`), and `true_prob`. Names assign unique row IDs, as in
  [`report_oc_overview()`](https://docs.crmpack.org/reference/report_oc_overview.md).
  Custom functions must return a named list of numeric vectors keyed by
  `as.character(dose)` on the scenario's grid; omitted doses remain
  missing. An entirely missing numeric vector means unavailable.

- sd:

  Include SD in per-dose patient and DLT counts, and patient SUM cells.

- sum_column:

  Include SUM for the two patient-count rows (`n_pat_per_dose` and
  `n_dlt_per_dose`). Its mean and optional SD summarize per-trial
  totals, including placebo; dose-level SDs are never added.

- stop_columns:

  Include STOP and MAX only for selection/probability rows. STOP reports
  toxicity stopping and MAX maximum-patient stopping, using the
  collection's configured categories (`Toxicity` and `Max patients`),
  exactly as `prop_stop_tox` and `prop_stop_max_patients` in
  [`oc_stat_registry()`](https://docs.crmpack.org/reference/oc_stat_registry.md).
  These count unions of terminal rule activations. They can overlap each
  other and dose recommendations; the columns do not form a partition. A
  missing recommendation alone does not establish toxicity stopping.
  Reports without the necessary metadata yield unavailable stop
  percentages.

- format:

  Output format; defaults to the unrounded long tibble.

- labels:

  Optional named statistic row-label overrides.

- scenario_labels:

  Optional named scenario group-label overrides.

- column_labels:

  Optional named dose/SUM/STOP/MAX display-label overrides. Dose keys
  are `as.character(dose)`.

- title:

  Optional table title (caption for pipe markdown).

- highlight:

  As in
  [`report_oc_overview()`](https://docs.crmpack.org/reference/report_oc_overview.md).
  Extremes compare the first component across dose cells within each
  statistic and scenario; SUM/STOP/MAX are excluded. Target-dose
  highlighting never interprets STOP as a missing recommendation, since
  stopping and recommendation are different outcomes.

- ...:

  Arguments passed to
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md)
  when rendering.

## Value

A `tbl_OCDetail` tibble with `scenario`, `stat`, `label`, `dose`,
`column`, `value`, and `formatted`, or a `knitr_kable` / `gt_tbl`.
`value` is a list-column retaining raw numeric cell components; `dose`
is numeric and missing for SUM/STOP/MAX. Column keys and
scenario/statistic IDs are stable independently of display labels. Dose
columns use the sorted union of the scenario grids, followed by
SUM/STOP/MAX when requested.

## Examples

``` r
sims <- GeneralSimulations(
  data = list(Data(x = c(1, 1), y = c(0, 1), doseGrid = 1:3),
              Data(x = c(1, 2), y = c(0, 0), doseGrid = 1:3)),
  doses = c(2, 3), seed = 1L, truth = function(dose) dose / 10
)
#> Used default patient IDs!
#> Used best guess cohort indices!
#> Used default patient IDs!
#> Used best guess cohort indices!
scenarios <- SimulationsSummaryList(Low = sims, High = sims)
detail <- report_oc_detail(scenarios, sd = TRUE, title = "Per-dose results")
report_table(detail, format = "kable")
#> 
#> 
#> Table: Per-dose results
#> 
#> |Scenario |Statistic        |         1|         2|         3|       SUM| STOP| MAX|
#> |:--------|:----------------|---------:|---------:|---------:|---------:|----:|---:|
#> |Low      |DLTs at dose     | 0.5 (0.7)| 0.0 (0.0)| 0.0 (0.0)| 0.5 (0.7)|    —|   —|
#> |Low      |Patients at dose | 1.5 (0.7)| 0.5 (0.7)| 0.0 (0.0)| 2.0 (0.0)|    —|   —|
#> |Low      |Dose selected:   |       0.0|      50.0|      50.0|         —|    —|   —|
#> |Low      |True P(DLT):     |     0.100|     0.200|     0.300|         —|    —|   —|
#> |High     |DLTs at dose     | 0.5 (0.7)| 0.0 (0.0)| 0.0 (0.0)| 0.5 (0.7)|    —|   —|
#> |High     |Patients at dose | 1.5 (0.7)| 0.5 (0.7)| 0.0 (0.0)| 2.0 (0.0)|    —|   —|
#> |High     |Dose selected:   |       0.0|      50.0|      50.0|         —|    —|   —|
#> |High     |True P(DLT):     |     0.100|     0.200|     0.300|         —|    —|   —|
plot(scenarios, type = "doseSelected")

plot(scenarios, type = "nPatients")
```
