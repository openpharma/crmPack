test_that("summary collections cache named summaries with shared metadata", {
  sims <- oc_test_sims()
  x <- SimulationsSummaryList(First = sims, Second = sims, target = c(0.1, 0.2))
  expect_s4_class(x, "SimulationsSummaryList")
  expect_true(validObject(x))
  expect_named(x@summaries, c("First", "Second"))
  expect_equal(x@summaries$First, summary(sims, target = c(0.1, 0.2)))
  expect_equal(x@simulations$First, sims)
  expect_equal(x@stop_categories$First, list())
  registry <- oc_stat_registry(x)
  expect_equal(
    registry$prop_stop_by_label$fun(sims, x@summaries$First, "First"),
    as.list(h_calc_report_label_percentage(sims@stop_report))
  )
  expect_equal(
    SimulationsSummaryList(list(First = sims))@simulations,
    list(First = sims)
  )
  expect_error(SimulationsSummaryList(sims), "names")
  expect_error(SimulationsSummaryList(A = sims, A = sims), "names")
  expect_error(SimulationsSummaryList(), "names")
  expect_error(
    SimulationsSummaryList(A = sims, target = c(.3, .2)),
    "increasing"
  )
  sims@truth <- NULL
  expect_error(SimulationsSummaryList(A = sims), "No truth")
})

test_that("summary collections resolve labels independently for each scenario", {
  labeled <- oc_test_sims()
  partial <- labeled
  colnames(partial@stop_report)[1:2] <- NA_character_
  unlabeled <- labeled
  colnames(unlabeled@stop_report) <- NULL
  missing <- labeled
  colnames(missing@stop_report) <- rep(NA_character_, 4)
  legacy <- unlabeled
  attr(legacy@stop_report, "stopping_classes") <- NULL
  x <- SimulationsSummaryList(
    Labeled = labeled,
    Partial = partial,
    Unlabeled = unlabeled,
    Missing = missing,
    Legacy = legacy
  )
  expect_equal(x@stop_categories$Labeled, list())
  expect_equal(x@stop_categories$Partial, list())
  defaults <- list(
    Toxicity = rep("StoppingLowestDoseHSRBeta", 2),
    `Max patients` = "StoppingMinPatients",
    Other = "StoppingTDCIRatio"
  )
  expect_equal(x@stop_categories$Unlabeled, defaults)
  expect_equal(x@stop_categories$Missing, defaults)
  expect_length(x@stop_categories$Legacy, 0L)
  out <- report_oc_overview(x, stats = "prop_stop_by_label")
  expect_equal(
    unlist(out$value[
      out$scenario == "Unlabeled" &
        out$stat %in% paste0("prop_stop_by_label::", names(defaults))
    ]),
    c(200 / 3, 200 / 3, 100 / 3)
  )
  expect_equal(
    report_stop_reasons(partial, x@stop_categories$Partial)$label,
    c("size", "precision")
  )
})

test_that("default stopping categories count unions and explicit mappings override", {
  sims <- oc_test_sims()
  result <- report_stop_reasons(sims)
  expect_equal(result$label, c("Toxicity", "Max patients", "Other"))
  expect_equal(result$n, c(2, 2, 1))
  expect_equal(
    report_stop_reasons(sims, list())$label,
    colnames(sims@stop_report)
  )
  x <- SimulationsSummaryList(
    A = sims,
    stop_categories = list(Toxicity = "precision")
  )
  expect_equal(x@stop_categories$A, list(Toxicity = "precision"))
  registry <- oc_stat_registry(x)
  expect_equal(registry$prop_stop_tox$fun(sims, x@summaries$A, "A"), 100 / 3)
  expect_error(
    SimulationsSummaryList(
      A = sims,
      stop_categories = list(Toxicity = "unknown")
    ),
    "Unknown"
  )
  attr(sims@stop_report, "stopping_classes") <- NULL
  expect_equal(report_stop_reasons(sims)$label, colnames(sims@stop_report))
  x <- SimulationsSummaryList(A = sims)
  expect_true(is.na(oc_stat_registry(x)$prop_stop_tox$fun(
    sims,
    x@summaries$A,
    "A"
  )))
})

test_that("registry calculations and formats retain numeric components", {
  sims <- oc_test_sims()
  x <- SimulationsSummaryList(
    A = sims,
    target = c(0.1, 0.2),
    stop_categories = h_default_stop_categories(sims@stop_report)
  )
  registry <- oc_stat_registry(x, sd = TRUE)
  evaluate <- function(name) {
    h_eval_oc_stat(registry[[name]], sims, x@summaries$A, "A")
  }
  expect_equal(evaluate("n_pat_mean")$value[[1]], 5 / 3)
  expect_equal(evaluate("n_pat_mean_sd")$value[[1]], c(5 / 3, sd(c(3, 2, 0))))
  expect_equal(evaluate("n_pat_mean_sd")$formatted, "1.7 (1.5)")
  expect_equal(evaluate("n_pat_minmax")$formatted, "[0, 3]")
  expect_equal(evaluate("n_pat_quantiles")$value[[1]], c(.4, 2.8))
  expect_equal(evaluate("n_dlt_mean")$value[[1]], 1)
  expect_equal(evaluate("n_dlt_mean_sd")$value[[1]], c(1, 1))
  expect_equal(evaluate("prop_stop_tox")$value[[1]], 200 / 3)
  expect_equal(evaluate("prop_stop_max_patients")$value[[1]], 200 / 3)
  expect_equal(evaluate("prop_mtd_correct")$value[[1]], 200 / 3)
  expect_equal(evaluate("prop_mtd_over")$value[[1]], 0)
  expect_equal(evaluate("prop_mtd_none")$value[[1]], 100 / 3)
  expect_equal(
    unlist(evaluate("dose_selection")$value),
    c(100 / 3, 100 / 3, 100 / 3, 0)
  )
  expect_equal(evaluate("n_pat_per_dose")$value[[1]], c(2 / 3, sd(c(2, 0, 0))))
  expect_equal(evaluate("n_dlt_per_dose")$value[[2]], c(2 / 3, sd(c(1, 1, 0))))
  expect_equal(unlist(evaluate("true_prob")$value), c(.1, .2, .4))
  expect_equal(evaluate("n_above_target_mean_sd")$value[[1]], c(0, 0))
  expect_true(all(is.na(evaluate("duration_mean_sd")$value[[1]])))
  expect_true("additional:score" %in% names(registry))
  expect_false("additional:curve" %in% names(registry))
  expect_true(is.na(evaluate("additional:score")$value[[1]]))
  sims@additional_stats[[3]]$score <- 3
  expect_equal(
    h_eval_oc_stat(
      registry[["additional:score"]],
      sims,
      x@summaries$A,
      "A"
    )$value[[1]],
    2
  )
  expect_error(oc_stat_registry(quantiles = c(.9, .1)), "increasing")
  expect_error(oc_stat_registry(sd = NA))
  # Every offered entry satisfies the evaluation contract.
  for (stat in registry) {
    expect_s3_class(h_eval_oc_stat(stat, sims, x@summaries$A, "A"), "tbl_df")
  }
})

test_that("custom statistics support vector cells, multiple rows and relabeling", {
  sims <- oc_test_sims()
  summary <- summary(sims)
  custom <- OCStat(
    "Custom",
    function(sims, summary, scenario) list(one = 1:2, two = c(3, 4)),
    function(value) paste(value, collapse = "/")
  )
  result <- h_eval_oc_stat(custom, sims, summary, "A")
  expect_equal(result$label, c("Custom one", "Custom two"))
  expect_equal(result$formatted, c("1/2", "3/4"))
  stat <- oc_stat_registry()$n_dlt_mean
  stat$label <- "Relabeled"
  expect_equal(h_eval_oc_stat(stat, sims, summary, "A")$label, "Relabeled")
  expect_error(OCStat("", identity))
  expect_error(OCStat("A", 1))
  invalid <- OCStat("A", function(sims, summary, scenario) "bad")
  expect_error(h_eval_oc_stat(invalid, sims, summary, "A"), "numeric vector")
  invalid$fun <- function(sims, summary, scenario) list(1)
  expect_error(h_eval_oc_stat(invalid, sims, summary, "A"), "names")
})

test_that("duration uses recorded units and absent derived values remain unavailable", {
  sims <- oc_test_sims()
  sims <- .DASimulations(sims, trial_duration = c(2, 5, 8))
  x <- SimulationsSummaryList(A = sims)
  registry <- oc_stat_registry(x)
  expect_equal(registry$duration_mean_sd$fun(sims, x@summaries$A, "A"), c(5, 3))
  general <- GeneralSimulations(
    data = sims@data,
    doses = sims@doses,
    seed = 1L,
    truth = sims@truth
  )
  x <- SimulationsSummaryList(A = general)
  expect_equal(
    oc_stat_registry(x)$prop_stop_tox$fun(general, x@summaries$A, "A"),
    NA_real_
  )
  expect_equal(
    registry[["additional:score"]]$fun(general, x@summaries$A, "A"),
    NA_real_
  )
})

test_that("legacy or unlabeled reports do not imply zero stopping percentages", {
  sims <- oc_test_sims()
  colnames(sims@stop_report)[1:2] <- NA_character_
  x <- SimulationsSummaryList(A = sims)
  expect_true(is.na(oc_stat_registry(x)$prop_stop_tox$fun(
    sims,
    x@summaries$A,
    "A"
  )))
  expect_equal(
    h_calc_report_label_percentage(oc_test_sims()@stop_report),
    c(unsafe = 200 / 3, unsafe2 = 100 / 3, size = 200 / 3, precision = 100 / 3)
  )
  sims <- oc_test_sims()
  sims@additional_stats <- list(
    list(other = 1),
    list(other = 2),
    list(other = 3)
  )
  x <- SimulationsSummaryList(A = oc_test_sims(), B = sims)
  registry <- oc_stat_registry(x)
  expect_true(is.na(registry[["additional:score"]]$fun(
    sims,
    x@summaries$B,
    "B"
  )))
  expect_equal(registry[["additional:other"]]$fun(sims, x@summaries$B, "B"), 2)
})

test_that("collections reject unsupported data and preserve placebo totals", {
  sims <- oc_test_sims()
  sims@data[[2]]@doseGrid <- c(1, 2, 3)
  expect_error(SimulationsSummaryList(A = sims), "same dose grid")
  expect_error(
    SimulationsSummaryList(A = .DefaultComboSimulations()),
    "GeneralSimulations"
  )
  expect_error(
    SimulationsSummaryList(A = .DefaultDualSimulations()),
    "dual-endpoint"
  )
  sims <- oc_test_sims()
  sims@truth <- function(dose) rep(2, length(dose))
  expect_error(SimulationsSummaryList(A = sims), "probability")
  data <- Data(
    x = c(.001, 1, 1),
    y = c(0, 0, 1),
    doseGrid = c(.001, 1, 2),
    placebo = TRUE,
    ID = 1:3,
    cohort = rep(1L, 3)
  )
  sims <- GeneralSimulations(
    data = list(data, data),
    doses = c(1, 1),
    seed = 1L,
    truth = function(dose) dose / 10
  )
  x <- SimulationsSummaryList(A = sims)
  registry <- oc_stat_registry(x)
  expect_equal(registry$n_pat_mean$fun(sims, x@summaries$A, "A"), 3)
  expect_equal(registry$n_dlt_mean$fun(sims, x@summaries$A, "A"), 1)
})

test_that("above-target distributions use the requested quantiles", {
  sims <- oc_test_sims()
  x <- SimulationsSummaryList(A = sims, target = c(0.05, 0.15))
  registry <- oc_stat_registry(x, quantiles = c(0.25, 0.75))
  # Above-target counts are 1, 2, and 0 patients.
  expect_equal(
    registry$n_above_target_mean_sd$fun(sims, x@summaries$A, "A"),
    c(1, 1)
  )
  expect_equal(
    registry$n_above_target_minmax$fun(sims, x@summaries$A, "A"),
    c(0, 2)
  )
  expect_equal(
    registry$n_above_target_quantiles$fun(sims, x@summaries$A, "A"),
    c(0.5, 1.5)
  )
})

test_that("duration proxy counts distinct non-backfill cohorts, including repeated doses", {
  sims <- oc_test_sims()
  sims@data <- list(
    Data(
      x = rep(1, 5),
      y = rep(0, 5),
      doseGrid = c(1, 2, 4),
      cohort = c(2L, 2L, 4L, 7L, 9L),
      backfilled = c(FALSE, FALSE, FALSE, TRUE, TRUE)
    ),
    Data(
      x = rep(1, 4),
      y = rep(0, 4),
      doseGrid = c(1, 2, 4),
      cohort = c(1L, 2L, 3L, 4L)
    ),
    Data(doseGrid = c(1, 2, 4))
  )
  x <- SimulationsSummaryList(A = sims)
  registry <- oc_stat_registry(x)
  # Two and four escalation cohorts, plus one empty trial.
  expect_equal(
    registry$n_cohorts_mean_sd$fun(sims, x@summaries$A, "A"),
    c(2, 2)
  )
  expect_equal(
    registry$n_cohorts_minmax$fun(sims, x@summaries$A, "A"),
    c(0, 4)
  )
  expect_equal(
    registry$n_cohorts_quantiles$fun(sims, x@summaries$A, "A"),
    c(0.4, 3.6)
  )
  registry <- oc_stat_registry(x, quantiles = c(.25, .75))
  expect_equal(
    registry$n_cohorts_quantiles$fun(sims, x@summaries$A, "A"),
    c(1, 3)
  )
  out <- report_oc_overview(
    x,
    stats = c(
      "n_above_target_mean_sd",
      "n_above_target_minmax",
      "n_above_target_quantiles",
      "n_cohorts_mean_sd",
      "n_cohorts_minmax",
      "n_cohorts_quantiles"
    )
  )
  expect_equal(tail(out$formatted, 3), c("2.0 (2.0)", "[0, 4]", "[0.4, 3.6]"))
  expect_s3_class(report_table(out, format = "kable"), "knitr_kable")
})


test_that("maximum size without MTD counts joint events and unions of rules", {
  sims <- oc_test_sims()
  sims@stop_report <- cbind(sims@stop_report, size2 = c(FALSE, TRUE, TRUE))
  # Explicit labels support reports without class metadata, including legacy reports.
  x <- SimulationsSummaryList(
    A = sims,
    stop_categories = list(
      Toxicity = c("unsafe", "unsafe2"),
      `Max patients` = c("size", "size2")
    )
  )
  registry <- oc_stat_registry(x)
  evaluate <- function(sims) {
    registry$max_without_mtd$fun(sims, x@summaries$A, "A")
  }
  expect_equal(evaluate(sims), 100 / 3)
  expect_equal(
    registry$prop_stop_max_patients$fun(sims, x@summaries$A, "A"),
    200 / 3
  )
  sims@doses[] <- 1
  expect_equal(evaluate(sims), 0)
  sims@doses[] <- NA_real_
  expect_equal(evaluate(sims), 200 / 3)
  sims@stop_report[3, "size"] <- NA
  sims@stop_report[3, "size2"] <- FALSE
  expect_true(is.na(evaluate(sims)))
  sims@doses[3] <- 1
  expect_equal(evaluate(sims), 100 / 3)
})

test_that("explicit stopping categories distinguish zero activations from missing data", {
  sims <- oc_test_sims()
  attr(sims@stop_report, "stopping_classes") <- NULL
  sims@stop_report[, c("unsafe", "unsafe2")] <- FALSE
  x <- SimulationsSummaryList(
    A = sims,
    stop_categories = list(
      Toxicity = c("unsafe", "unsafe2"),
      `Max patients` = "size"
    )
  )
  out <- report_oc_overview(x, stats = c("prop_stop_tox", "max_without_mtd"))
  expect_equal(unlist(out$value), c(0, 100 / 3))
  expect_equal(out$formatted, c("0.0", "33.3"))
  sims@stop_report[1, "unsafe"] <- NA
  expect_true(is.na(oc_stat_registry(x)$prop_stop_tox$fun(
    sims,
    x@summaries$A,
    "A"
  )))
  general <- GeneralSimulations(
    data = sims@data,
    doses = sims@doses,
    seed = 1L,
    truth = sims@truth
  )
  expect_true(is.na(oc_stat_registry()$max_without_mtd$fun(general, NULL, "A")))
})

test_that("named stop categories work while preserving individual rule labels", {
  sims <- oc_test_sims()
  x <- SimulationsSummaryList(A = sims)
  registry <- oc_stat_registry(x)
  evaluate <- function(id) registry[[id]]$fun(sims, x@summaries$A, "A")
  expect_equal(
    names(evaluate("prop_stop_by_label")),
    colnames(sims@stop_report)
  )
  expect_equal(evaluate("prop_stop_tox"), 200 / 3)
  expect_equal(evaluate("prop_stop_max_patients"), 200 / 3)
  expect_equal(evaluate("max_without_mtd"), 100 / 3)
  detail <- report_oc_detail(x, stats = "prop_selected")
  expect_equal(
    unlist(detail$value[detail$column %in% c("STOP", "MAX")]),
    rep(200 / 3, 2)
  )
})
