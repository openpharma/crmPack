# Report Operating Characteristics Across Scenarios

Assemble selected statistics from a
[`SimulationsSummaryList()`](https://docs.crmpack.org/reference/SimulationsSummaryList-class.md)
without recomputing its summaries or running MCMC. Rendered tables have
statistics as rows and scenarios as columns by default. Use
`layout = "scenarios"` to place scenarios in rows with automatic
statistic headers and column groups. Arm sub-columns are not yet
supported.

## Usage

``` r
report_oc_overview(
  x,
  stats = c("n_pat_mean", "n_dlt_mean", "prop_stop_tox", "prop_mtd_correct",
    "prop_stop_max_patients", "prop_mtd_over"),
  format = c("tibble", "gt", "kable"),
  labels = NULL,
  scenario_labels = NULL,
  title = NULL,
  spanner = NULL,
  sd = FALSE,
  quantiles = c(0.1, 0.9),
  row_groups = NULL,
  layout = c("statistics", "scenarios"),
  highlight = NULL,
  toxicity_scenarios = NULL,
  ...
)
```

## Arguments

- x:

  A `SimulationsSummaryList`.

- stats:

  Nonempty character vector of
  [`oc_stat_registry()`](https://docs.crmpack.org/reference/oc_stat_registry.md)
  names, or a list mixing those names and
  [`OCStat()`](https://docs.crmpack.org/reference/OCStat.md) objects.
  Optional names assign unique statistic IDs; unnamed custom statistics
  get IDs `custom1`, etc., using their position in `stats`. Order
  determines statistic order.

- format:

  Output format; defaults to the long unrounded tibble.

- labels:

  Optional named character vector or named list of statistic-label
  overrides, keyed by the names in `stats`. Use a string to rename a
  statistic, or a named character vector inside a list to rename its
  individual rows, e.g.
  `list(prop_stop_by_label = c("Lowest dose unsafe" = "Unsafe"))`. A
  statistic-level string also supplies the prefix for its expanded rows.
  Flat expanded row IDs are also accepted.

- scenario_labels:

  Optional named character vector of scenario display-label overrides.
  Names identify original scenarios; partial overrides are allowed.

- title, spanner:

  Optional strings for the table title and the heading spanning all
  result columns. Pipe markdown combines them in its caption.

- sd, quantiles:

  Passed to
  [`oc_stat_registry()`](https://docs.crmpack.org/reference/oc_stat_registry.md)
  for per-dose SDs and quantile variants. Custom `OCStat` objects retain
  their own settings.

- row_groups:

  Optional named character vector or named list mapping statistics to
  group labels, with the same nesting syntax as `labels` for individual
  rows. A statistic mapping applies to all its expanded rows; specific
  row mappings take precedence. Grouped expanded rows show just their
  row names, omitting the statistic prefix unless `labels` explicitly
  sets it. gt shows native row sections; markdown adds a Group column.
  With scenarios in rows, these groups become column spanners in gt and
  column-label prefixes in markdown and data frames.

- layout:

  Table layout: `"statistics"` (default) puts statistics in rows;
  `"scenarios"` puts scenarios in rows, with short labels and automatic
  column groups for built-in count summaries and MTD classification
  percentages. A gt footnote defines "Stopped" as no final MTD
  recommendation when that statistic is selected. `stats` has the same
  default in both layouts; custom statistics keep their own labels.
  Explicit `labels` override the short labels; `row_groups` replaces
  automatic groups (`NULL` disables them). Layout is stored for
  subsequent
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md)
  calls; numeric values are unchanged.

- highlight:

  Optional named list mapping selected statistic IDs to `"target_dose"`,
  `"highest"`, or `"lowest"`. Target highlighting requires dose metadata
  (`dose_rows = TRUE` in
  [`OCStat()`](https://docs.crmpack.org/reference/OCStat.md)). Extremes
  compare the first numeric component across expanded rows within each
  statistic and scenario, including no recommendation for selection
  statistics. All ties are highlighted; missing values are omitted.
  Scalar statistics cannot be highlighted. See
  [`report_export()`](https://docs.crmpack.org/reference/report_export.md)
  for editable Word and Excel output and
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md)
  for appearance controls.

- toxicity_scenarios:

  Optional
  [`ToxicityScenarios()`](https://docs.crmpack.org/reference/ToxicityScenarios-class.md)
  supplying a leading `True dose toxicity` section (dose columns in the
  scenarios layout). Scenario names must match `x`, regardless of order,
  and the dose grid must match every simulation grid. Probabilities use
  two decimal places. Labels, row groups and highlighting can refer to
  `true_toxicity`; target highlighting uses the supplied scenarios and
  their target.

- ...:

  Arguments passed to
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md)
  when rendering.

## Value

A `tbl_OCOverview` tibble with columns `scenario`, `stat`, `label`,
`value`, and `formatted`, or a `knitr_kable` / `gt_tbl`. `value` is a
numeric list-column retaining all cell components, such as mean and SD.
Scenario names and statistic IDs remain unchanged by display-label
overrides.

Named multi-row results align by row name, in order of first appearance
within each statistic. Their union is included across scenarios;
unavailable rows receive `NA` and render as an em dash. An entirely
missing scalar result can stand in for an unavailable multi-row
statistic. Other mixtures of scalar and multi-row results are errors.
Missing numeric components in an existing cell retain the statistic's
own formatting.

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
overview <- report_oc_overview(
  scenarios, stats = c("n_pat_mean_sd", "prop_mtd_correct"),
  labels = c(n_pat_mean_sd = "Patients, mean (SD)"),
  scenario_labels = c(Low = "Low toxicity"),
  title = "Simulation results", spanner = "Target: 20-35%"
)
report_table(overview, format = "kable")
#> 
#> 
#> Table: Simulation results — Target: 20-35%
#> 
#> |Statistic           | Low toxicity|      High|
#> |:-------------------|------------:|---------:|
#> |Patients, mean (SD) |    2.0 (0.0)| 2.0 (0.0)|
#> |MTD correct (%)     |        100.0|     100.0|
report_oc_overview(scenarios, layout = "scenarios", format = "kable")
#> 
#> 
#> |Scenario | # Patients Mean| # DLTs Mean| Stop: Toxicity (%)| % of trials declaring an MTD with true DLT rate in Target dose| Stop: Max patients (%)| % of trials declaring an MTD with true DLT rate in Overdose|
#> |:--------|---------------:|-----------:|------------------:|--------------------------------------------------------------:|----------------------:|-----------------------------------------------------------:|
#> |Low      |             2.0|         0.5|                 NA|                                                          100.0|                     NA|                                                         0.0|
#> |High     |             2.0|         0.5|                 NA|                                                          100.0|                     NA|                                                         0.0|
custom <- OCStat("Trials simulated", function(sims, summary, scenario) {
  summary@nsim
}, "%.0f")
report_oc_overview(scenarios, stats = list("n_pat_mean", trials = custom))
#> # A tibble: 4 × 5
#>   scenario stat       label            value     formatted
#>   <chr>    <chr>      <chr>            <list>    <chr>    
#> 1 Low      n_pat_mean Patients mean    <dbl [1]> 2.0      
#> 2 High     n_pat_mean Patients mean    <dbl [1]> 2.0      
#> 3 Low      trials     Trials simulated <int [1]> 2        
#> 4 High     trials     Trials simulated <int [1]> 2        
```
