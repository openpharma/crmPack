#' Named Operating-Characteristics Reporting Configurations
#'
#' Convenience wrappers for comprehensive summaries, recommendation summaries,
#' trial outcomes and per-dose mean (SD) reporting layouts.
#' Each wrapper fixes the statistics, labels and grouping for its configuration.
#' Titles and captions are supplied separately; the underlying reporting
#' functions retain their own defaults.
#'
#' @details
#' `report_oc_overview_comprehensive()` places statistics in rows, with stopping-rule
#' labels, dose selection, correct selection, patient counts, patients above
#' target, escalation cohort counts and per-dose patient/DLT counts. Count
#' summaries include mean (SD), min/max and 10th/90th percentiles.
#'
#' `report_oc_overview_recommendation()` places scenarios in rows, with recommendation
#' classifications and mean/min/max patient and DLT counts.
#'
#' `report_oc_overview_trial_outcomes()` places scenarios in rows, with mean patient/DLT
#' counts and toxicity stopping, correct selection, maximum sample size without
#' an MTD recommendation, and overestimated MTD percentages.
#'
#' `report_oc_detail_mean_sd()` reports per-dose counts with SDs, dose selection
#' and true toxicity probabilities, with scenarios as row groups.
#'
#' @param x A [SimulationsSummaryList()].
#' @param title Optional table title.
#' @param spanner Optional heading spanning result columns.
#' @param ... Additional arguments to [report_oc_overview()] or
#'   [report_oc_detail()], such as `format`, `scenario_labels`, and `highlight`. Overview wrappers also
#'   accept `toxicity_scenarios` to include true dose toxicity probabilities. Arguments
#'   fixed by the chosen configuration cannot be supplied again here.
#' @return A `tbl_OCOverview` or `tbl_OCDetail` tibble by default, or the
#'   rendered table when a `format` is supplied via `...`.
#' @seealso [report_oc_overview()], [report_oc_detail()]
#' @export
report_oc_overview_comprehensive <- function(
  x,
  title = NULL,
  spanner = NULL,
  ...
) {
  report_oc_overview(
    x,
    stats = c(
      "prop_stop_by_label",
      "dose_selection",
      "prop_mtd_correct",
      "n_pat_mean_sd",
      "n_pat_minmax",
      "n_pat_quantiles",
      "n_above_target_mean_sd",
      "n_above_target_minmax",
      "n_above_target_quantiles",
      "n_cohorts_mean_sd",
      "n_cohorts_minmax",
      "n_cohorts_quantiles",
      "n_pat_per_dose",
      "n_dlt_per_dose"
    ),
    sd = TRUE,
    quantiles = c(0.1, 0.9),
    labels = list(
      dose_selection = c(none = "None"),
      n_pat_mean_sd = "Mean (SD)",
      n_pat_minmax = "Min-max",
      n_pat_quantiles = "10th/90th percentiles",
      n_above_target_mean_sd = "Mean (SD)",
      n_above_target_minmax = "Min-max",
      n_above_target_quantiles = "10th/90th percentiles",
      n_cohorts_mean_sd = "Mean (SD)",
      n_cohorts_minmax = "Min-max",
      n_cohorts_quantiles = "10th/90th percentiles"
    ),
    row_groups = c(
      prop_stop_by_label = "Stop reason (%)",
      dose_selection = "Dose selection (%)",
      prop_mtd_correct = "Correct dose selected (%)",
      n_pat_mean_sd = "Total patients",
      n_pat_minmax = "Total patients",
      n_pat_quantiles = "Total patients",
      n_above_target_mean_sd = "Patients above target",
      n_above_target_minmax = "Patients above target",
      n_above_target_quantiles = "Patients above target",
      n_cohorts_mean_sd = "Duration proxy (escalation cohorts)",
      n_cohorts_minmax = "Duration proxy (escalation cohorts)",
      n_cohorts_quantiles = "Duration proxy (escalation cohorts)",
      n_pat_per_dose = "Patients per dose, mean (SD)",
      n_dlt_per_dose = "DLTs per dose, mean (SD)"
    ),
    title = title,
    spanner = spanner,
    ...
  )
}

#' @rdname report_oc_overview_comprehensive
#' @export
report_oc_overview_recommendation <- function(x, title = NULL, ...) {
  report_oc_overview(
    x,
    layout = "scenarios",
    stats = c(
      "prop_mtd_under",
      "prop_mtd_correct",
      "prop_mtd_over",
      "prop_mtd_none",
      "n_pat_mean",
      "n_pat_minmax",
      "n_dlt_mean",
      "n_dlt_minmax"
    ),
    title = title,
    ...
  )
}

#' @rdname report_oc_overview_comprehensive
#' @export
report_oc_overview_trial_outcomes <- function(
  x,
  title = NULL,
  spanner = NULL,
  ...
) {
  report_oc_overview(
    x,
    layout = "scenarios",
    stats = c(
      "n_pat_mean",
      "n_dlt_mean",
      "prop_stop_tox",
      "prop_mtd_correct",
      "max_without_mtd",
      "prop_mtd_over"
    ),
    labels = c(
      prop_stop_tox = "Stop: Toxicity",
      prop_mtd_correct = "Correctly chosen MTD",
      max_without_mtd = "Reaching max without MTD",
      prop_mtd_over = "Overestimated MTD"
    ),
    row_groups = c(
      n_pat_mean = "# Patients",
      n_dlt_mean = "# DLTs",
      prop_stop_tox = "% of trials with",
      prop_mtd_correct = "% of trials with",
      max_without_mtd = "% of trials with",
      prop_mtd_over = "% of trials with"
    ),
    title = title,
    spanner = spanner,
    ...
  )
}

#' @rdname report_oc_overview_comprehensive
#' @export
report_oc_detail_mean_sd <- function(x, title = NULL, ...) {
  report_oc_detail(
    x,
    sd = TRUE,
    labels = c(
      n_dlt_per_dose = "Patients with DLTs, mean (SD)",
      n_pat_per_dose = "Patients, mean (SD)"
    ),
    title = title,
    ...
  )
}
