#' Simulation Reporting Accessors
#'
#' Extract unformatted operating characteristics without rerunning simulations.
#' Per-dose summaries include unvisited grid doses, counting zero patients and
#' DLTs in trials that did not visit a dose. Counts include placebo observations. Placebo is excluded from target doses.
#' These accessors support single-agent binary-toxicity simulations; combination,
#' hierarchical, and ordinal outcomes are not supported.
#'
#' @param sims A nonempty [`GeneralSimulations`] object with binary [`Data`]
#'   observations. `report_stop_reasons()` also accepts a simulation summary
#'   with a matrix `stop_report` slot.
#' @param quantiles Numeric probabilities at which to summarize sample size.
#' @param target Target toxicity probability or increasing length-two interval,
#'   including both bounds. For a scalar, the correct MTD is the highest active grid
#'   dose with true DLT probability at or below target. Recommendations
#'   matching that dose within numerical tolerance count as correct. Lower doses
#'   are underestimated and higher doses overestimated. If all active doses exceed
#'   target, every dose is overestimated and no recommendation is correct.
#'   If all qualify, the highest active dose is correct.
#' @param stop_categories Optional named list mapping category names to stopping
#'   rule report labels or one-based column positions. A label matches every
#'   column with that label. Categories count trials where any mapped rule fired,
#'   rather than adding percentages. Unmapped labels remain as individual rows.
#'   With `NULL`, use class-based PMDA-style defaults: `Toxicity` for
#'   `StoppingLowestDoseHSRBeta`, `Max patients` for `StoppingMinPatients` and
#'   `StoppingMinCohorts`, and `Other` for other bundled rules. Missing-dose,
#'   composite and wrapper rules are `Other`: their class alone does not prove
#'   toxicity. Unknown classes and legacy reports without metadata retain their
#'   labels. When no report labels are available, rule class names are used as
#'   fallback labels. `list()` requests individual rules. These are rule activations,
#'   not mutually exclusive causes of termination; minimum-size rules may also
#'   be gates inside composite rules.
#'   Set stopping rules' `report_label`s to obtain readable output. Repeated
#'   individual labels receive unique display names in column order.
#'
#' @return A tibble, depending on the accessor called:
#'
#'   - Dose selection has `dose` (`NA` for no recommendation), `n`, and `percent`;
#'       its denominator includes all trials.
#'   - Per-dose patient summaries have `dose`, `mean`, `sd`, `min`, `max`; DLT summaries have
#'     `dose`, `mean`, `sd`. Sample size has `mean`, `sd`, `min`, `max` and
#'     quantile columns named `q<percent>`. SD is `NA` for one trial.
#'   - Stop reasons have `label`, `rule_class`, `n`, `percent`; overlapping rules
#'     or categories need not sum to 100. Missing stop outcomes propagate.
#'   - MTD classification has `classification`, `n`, `percent`, with categories
#'     `correct`, `overestimated`, `underestimated`, `none`. Only missing final
#'     recommendations count as `none`. For scalar targets with all active doses above
#'     target, these also count as `correct`, so the categories overlap.
#'     Percentages always use all trials as their denominator.
#'
#' @examples
#' sims <- GeneralSimulations(
#'   data = list(Data(x = c(1, 1), y = c(0, 1), doseGrid = 1:3)),
#'   doses = 2, seed = 1L, truth = function(dose) dose / 10
#' )
#' report_dose_selection(sims)
#' report_patients_per_dose(sims)
#' report_dlts_per_dose(sims)
#' report_sample_size(sims)
#' report_mtd_classification(sims, target = c(0.2, 0.35))
#' @name report_simulations
NULL

#' Validate Single-Agent Reporting Inputs
#' @param sims Simulation object.
#' @return The common dose grid, invisibly.
#' @keywords internal
h_report_dose_grid <- function(sims) {
  assert_class(sims, "GeneralSimulations")
  if (!length(sims@data)) {
    stop("Reporting requires at least one simulated trial.")
  }
  grid <- sims@data[[1L]]@doseGrid
  for (data in sims@data) {
    if (
      !is(data, "Data") || is(data, "DataOrdinal") || !all(data@y %in% c(0, 1))
    ) {
      stop("Reporting requires single-agent binary-toxicity Data objects.")
    }
    if (!identical(data@doseGrid, grid)) {
      stop("All simulated trials must use the same dose grid.")
    }
  }
  invisible(grid)
}

#' Count Observations at Each Dose in Each Trial
#' @param doses List of numeric dose vectors.
#' @param grid Common dose grid.
#' @return A dose-by-trial matrix of counts.
#' @keywords internal
h_report_dose_counts <- function(doses, grid) {
  counts <- vapply(
    doses,
    function(x) {
      index <- match_within_tolerance(x, grid)
      if (anyNA(index)) {
        stop("Observed doses must match the dose grid.")
      }
      tabulate(index, nbins = length(grid))
    },
    integer(length(grid))
  )
  matrix(counts, nrow = length(grid), ncol = length(doses))
}

#' Calculate Empirical Percentages
#' @param x Numeric observations; missing values remain in the denominator.
#' @param levels Numeric values to include, including missing values if needed.
#' @return A tibble with dose, count, and percent columns.
#' @keywords internal
h_report_percentages <- function(x, levels = sort(unique(x))) {
  counts <- tabulate(match(x, levels), nbins = length(levels))
  tibble::tibble(dose = levels, n = counts, percent = counts / length(x) * 100)
}

#' @rdname report_simulations
#' @export
report_dose_selection <- function(sims) {
  grid <- h_report_dose_grid(sims)
  selected <- sims@doses
  index <- match_within_tolerance(selected, grid)
  if (any(is.na(index) & !is.na(selected))) {
    stop(
      "Selected doses must match the dose grid or be NA (no recommendation)."
    )
  }
  h_report_percentages(grid[index], c(grid, NA_real_))
}

#' Summarize Per-Trial Counts
#' @param counts Dose-by-trial matrix.
#' @param grid Dose grid.
#' @return A tibble of dose-wise count summaries.
#' @keywords internal
h_report_count_summary <- function(counts, grid) {
  tibble::tibble(
    dose = grid,
    mean = rowMeans(counts),
    sd = apply(counts, 1L, stats::sd),
    min = apply(counts, 1L, min),
    max = apply(counts, 1L, max)
  )
}

#' @rdname report_simulations
#' @export
report_patients_per_dose <- function(sims) {
  grid <- h_report_dose_grid(sims)
  h_report_count_summary(
    h_report_dose_counts(lapply(sims@data, slot, "x"), grid),
    grid
  )
}

#' @rdname report_simulations
#' @export
report_dlts_per_dose <- function(sims) {
  grid <- h_report_dose_grid(sims)
  doses <- lapply(sims@data, function(data) data@x[data@y == 1])
  result <- h_report_count_summary(h_report_dose_counts(doses, grid), grid)
  result[c("dose", "mean", "sd")]
}

#' @rdname report_simulations
#' @export
report_sample_size <- function(sims, quantiles = c(0.025, 0.5, 0.975)) {
  h_report_dose_grid(sims)
  assert_numeric(
    quantiles,
    lower = 0,
    upper = 1,
    any.missing = FALSE,
    unique = TRUE
  )
  n <- vapply(sims@data, function(data) length(data@x), integer(1))
  values <- c(mean = mean(n), sd = stats::sd(n), min = min(n), max = max(n))
  qs <- stats::quantile(n, quantiles, names = FALSE)
  names(qs) <- if (length(quantiles)) {
    paste0("q", 100 * quantiles)
  } else {
    character()
  }
  tibble::as_tibble_row(as.list(c(values, qs)))
}

#' @rdname report_simulations
#' @export
report_mtd_classification <- function(sims, target) {
  grid <- h_report_dose_grid(sims)
  assert_numeric(
    target,
    min.len = 1L,
    max.len = 2L,
    lower = 0,
    upper = 1,
    any.missing = FALSE
  )
  if (length(target) == 2L && target[1L] >= target[2L]) {
    stop("target must be strictly increasing.")
  }
  truth <- get_simulation_truth(sims)
  assert_function(truth)
  selected <- !is.na(sims@doses)
  category <- rep("none", length(selected))
  no_mtd <- FALSE
  if (length(target) == 1L) {
    if (sims@data[[1L]]@placebo) {
      grid <- grid[-1L]
    }
    probs <- h_toxicity_prob(truth, grid, "truth")
    eligible <- h_true_mtd(grid, probs, target)
    no_mtd <- !length(eligible)
    category[selected] <- if (no_mtd) {
      "overestimated"
    } else {
      mtd <- eligible
      doses <- sims@doses[selected]
      at_mtd <- !is.na(match_within_tolerance(doses, mtd))
      ifelse(
        at_mtd,
        "correct",
        ifelse(doses < mtd, "underestimated", "overestimated")
      )
    }
  } else {
    probs <- if (any(selected)) truth(sims@doses[selected]) else numeric()
    assert_numeric(
      probs,
      len = sum(selected),
      lower = 0,
      upper = 1,
      any.missing = FALSE
    )
    placebo <- sims@data[[1L]]@placebo &
      !is.na(match_within_tolerance(sims@doses[selected], grid[1L]))
    category[selected] <- ifelse(
      placebo | probs < target[1L],
      "underestimated",
      ifelse(probs > target[2L], "overestimated", "correct")
    )
  }
  levels <- c("correct", "overestimated", "underestimated", "none")
  n <- tabulate(match(category, levels), nbins = length(levels))
  if (no_mtd) {
    n[1L] <- sum(!selected)
  }
  tibble::tibble(
    classification = levels,
    n = n,
    percent = n / length(selected) * 100
  )
}

#' @rdname report_simulations
#' @export
report_stop_reasons <- function(sims, stop_categories = NULL) {
  if (
    !isS4(sims) ||
      !methods::.hasSlot(sims, "stop_report") ||
      !is.matrix(sims@stop_report)
  ) {
    stop("sims must have a matrix stop_report slot.")
  }
  h_report_stop_reasons(
    sims@stop_report,
    if (is.null(stop_categories)) {
      h_default_stop_categories(sims@stop_report)
    } else {
      stop_categories
    }
  )
}

#' Summarize Stopping Outcomes
#' @param report Matrix of stopping outcomes.
#' @param categories Optional named list mapping categories to labels or positions.
#' @return A tibble of rule or category activation percentages.
#' @keywords internal
h_report_stop_reasons <- function(report, categories = NULL) {
  labels <- h_stop_report_labels(report)
  keep <- which(!is.na(labels))
  labels <- labels[keep]
  classes <- attr(report, "stopping_classes")
  groups <- stats::setNames(as.list(keep), labels)
  if (!is.null(categories)) {
    assert_list(categories, names = "unique")
    if (any(!nzchar(names(categories)))) {
      stop("Category names must be nonempty.")
    }
    mapped_groups <- lapply(categories, function(category) {
      if (is.numeric(category)) {
        assert_integerish(
          category,
          lower = 1L,
          upper = ncol(report),
          min.len = 1L,
          any.missing = FALSE
        )
        return(unique(as.integer(category)))
      }
      assert_character(category, min.len = 1L, any.missing = FALSE)
      if (!all(category %in% labels)) {
        stop("Unknown stop report label in stop_categories.")
      }
      keep[labels %in% category]
    })
    mapped <- unlist(mapped_groups, use.names = FALSE)
    groups <- c(mapped_groups, groups[!keep %in% mapped])
  }
  if (length(groups)) {
    names(groups) <- make.unique(names(groups))
  }
  n <- vapply(
    groups,
    function(index) {
      sum(apply(report[, index, drop = FALSE], 1L, any))
    },
    numeric(1)
  )
  rule_class <- vapply(
    groups,
    function(index) {
      if (length(index) == 1L && !is.null(classes)) {
        unname(classes[index])
      } else {
        NA_character_
      }
    },
    character(1)
  )
  tibble::tibble(
    label = as.character(names(groups)),
    rule_class = unname(rule_class),
    n = unname(n),
    percent = unname(n) / nrow(report) * 100
  )
}

#' Resolve Stopping Report Labels
#' @param report Logical stop report matrix with optional class metadata.
#' @return Report labels, using rule classes when no labels are available.
#' @keywords internal
#' @noRd
h_stop_report_labels <- function(report) {
  labels <- colnames(report)
  if (any(!is.na(labels))) {
    labels
  } else {
    unname(attr(report, "stopping_classes"))
  }
}

#' Resolve Default Stopping Categories from Rule Classes
#' @param report Logical stop report matrix with optional class metadata.
#' @return Named list mapping default categories to column positions.
#' @keywords internal
#' @noRd
h_default_stop_categories <- function(report) {
  classes <- unname(attr(report, "stopping_classes"))
  # Explicitly enumerate bundled classes; unknown/custom classes stay unmapped.
  other <- c(
    "StoppingMissingDose",
    "StoppingCohortsNearDose",
    "StoppingDoseStabilized",
    "StoppingPatientsNearDose",
    "StoppingTargetProb",
    "StoppingMTDdistribution",
    "StoppingMTDCV",
    "StoppingTargetBiomarker",
    "StoppingSpecificDose",
    "StoppingHighestDose",
    "StoppingTDCIRatio",
    "StoppingMaxGainCIRatio",
    "StoppingList",
    "StoppingAll",
    "StoppingAny",
    "StoppingOrdinal",
    "StoppingExternal"
  )
  groups <- list(
    Toxicity = which(classes == "StoppingLowestDoseHSRBeta"),
    `Max patients` = which(
      classes %in% c("StoppingMinPatients", "StoppingMinCohorts")
    ),
    Other = which(classes %in% other)
  )
  groups[lengths(groups) > 0L]
}
