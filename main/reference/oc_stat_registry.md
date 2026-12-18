# Built-in Operating Characteristics Registry

Returns a fresh named list of `OCStat` objects. Select entries by name,
change their labels, or mix them with custom `OCStat`s for subsequent
table assembly. Nothing is calculated until an entry's `fun` is called.

## Usage

``` r
oc_stat_registry(x = NULL, sd = FALSE, quantiles = c(0.1, 0.9))
```

## Arguments

- x:

  Optional `SimulationsSummaryList`, supplying category mappings and
  additional-statistic candidates. Without it, cached summaries supply
  the target and class-based stopping defaults are used.

- sd:

  Include SD in per-dose count cells.

- quantiles:

  Increasing pair of probabilities for the quantile variants.

## Value

A named list of `OCStat` objects.

## Details

Built-ins include `n_pat_*`, `n_dlt_*`, `n_above_target_*`, and
`n_cohorts_*` with suffixes `mean`, `mean_sd`, `minmax`, `quantiles`;
`prop_stop_tox`, `prop_stop_max_patients`, `max_without_mtd`,
`prop_stop_by_label`; `prop_mtd_correct`, `prop_mtd_over`,
`prop_mtd_under`, `prop_mtd_none`; `dose_selection`; `duration_mean_sd`;
`n_pat_per_dose`, `n_dlt_per_dose`, `prop_selected`, and `true_prob`.
Percentages are on a 0–100 scale, true probabilities on 0–1.

`dose_selection` shows no recommendation first, followed by every grid
dose. A highest dose recommendation is not interpreted as evidence that
the highest dose is safe. Duration is taken from
`DASimulations@trial_duration` in its original units; it is unavailable
for other designs. The separate `n_cohorts_*` entries summarize the
number of distinct non-backfill dose escalation cohorts per trial as a
duration proxy, including cohorts treated at an unchanged dose. Backfill
patients are excluded before counting cohort IDs; when the data class
has no backfill indicator, all cohorts are counted. Empty trials count
as zero cohorts. Stop rows use category unions, so overlapping rules are
never double counted. Missing stop reports or class metadata produce
`NA` for default category percentages. `max_without_mtd` counts trials
where a maximum-patient stopping rule fired and no final MTD was
recommended, using the same category mapping as
`prop_stop_max_patients`. It includes all trials in its denominator.
`prop_stop_by_label` uses the collection's category mapping, or
individual labels when that mapping is empty. Named category statistics
use class-based defaults when the collection preserves individual
labels. Missing numeric data propagate.

With `x`, scalar numeric `additional_stats` stored for every trial
become candidate entries named `additional:<name>`, reporting the
per-trial mean. Non-scalar or nonnumeric derived values are not offered.
An entry unavailable in a particular scenario evaluates to `NA`.

## Examples

``` r
names(oc_stat_registry())
#>  [1] "n_pat_mean"               "n_pat_mean_sd"           
#>  [3] "n_pat_minmax"             "n_pat_quantiles"         
#>  [5] "n_dlt_mean"               "n_dlt_mean_sd"           
#>  [7] "n_dlt_minmax"             "n_dlt_quantiles"         
#>  [9] "n_above_target_mean"      "n_above_target_mean_sd"  
#> [11] "n_above_target_minmax"    "n_above_target_quantiles"
#> [13] "n_cohorts_mean"           "n_cohorts_mean_sd"       
#> [15] "n_cohorts_minmax"         "n_cohorts_quantiles"     
#> [17] "prop_stop_tox"            "prop_stop_max_patients"  
#> [19] "max_without_mtd"          "prop_stop_by_label"      
#> [21] "prop_mtd_correct"         "prop_mtd_over"           
#> [23] "prop_mtd_under"           "prop_mtd_none"           
#> [25] "dose_selection"           "duration_mean_sd"        
#> [27] "n_pat_per_dose"           "n_dlt_per_dose"          
#> [29] "prop_selected"            "true_prob"               
stat <- oc_stat_registry()$n_pat_mean_sd
stat$label <- "Total patients, mean (SD)"
```
