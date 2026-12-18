## show-HierarchicalSimulations ----

test_that("show-HierarchicalSimulations works correctly", {
  expect_snapshot(show(.HierarchicalSimulations()))
})

skip_on_cran_but_not_ci()

testthat::local_mocked_bindings(
  .DefaultSimulations = function(...) {
    readRDS(testthat::test_path("fixtures", "default_simulations.Rds"))
  }
)

testthat::local_mocked_bindings(
  .DefaultDualSimulations = function(...) {
    readRDS(testthat::test_path("fixtures", "default_dual_simulations.Rds"))
  }
)

testthat::local_mocked_bindings(
  .DefaultPseudoSimulations = function(...) {
    readRDS(testthat::test_path("fixtures", "default_pseudo_simulations.Rds"))
  }
)

testthat::local_mocked_bindings(
  .DefaultPseudoDualSimulations = function(...) {
    readRDS(testthat::test_path(
      "fixtures",
      "default_pseudo_dual_simulations.Rds"
    ))
  }
)

testthat::local_mocked_bindings(
  .DefaultPseudoDualFlexiSimulations = function(...) {
    readRDS(testthat::test_path(
      "fixtures",
      "default_pseudo_dual_flexi_simulations.Rds"
    ))
  }
)

# plot ----

## plot-GeneralSimulations ----

test_that("plot-GeneralSimulations works correctly", {
  mySims <- .DefaultSimulations()

  # Test default plot (trajectory above survival, doses tried to the right)
  result <- plot(mySims)
  expect_s3_class(result, "gtable")
  expect_equal(dim(result), c(1, 2))
  expect_equal(dim(result$grobs[[1L]]), c(2, 1))
  expect_true(all(c("heights", "widths", "grobs") %in% names(result)))

  # Test trajectory plot only
  result_trajectory <- plot(mySims, type = "trajectory")
  expect_s3_class(result_trajectory, "ggplot")
  expect_equal(result_trajectory$labels$x, "Patient")
  expect_equal(result_trajectory$labels$y, "Dose Level")
  expect_equal(
    result_trajectory$scales$get_scales("y")$breaks,
    mySims@data[[1L]]@doseGrid
  )
  expect_doppel("plot_generalSims_trajectory", result_trajectory)

  # Test dosesTried plot only
  result_doses <- plot(mySims, type = "dosesTried")
  expect_s3_class(result_doses, "ggplot")
  expect_equal(result_doses$labels$x, "Dose level")
  expect_equal(result_doses$labels$y, "Proportion of patients [%]")
  expect_doppel("plot_generalSims_dosesTried", result_doses)

  # Test both plot types explicitly
  result_both <- plot(mySims, type = c("trajectory", "dosesTried"))
  expect_s3_class(result_both, "gtable")
  expect_equal(dim(result_both), c(1, 2))
})

test_that("trial survival counts trials reaching each patient", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(1, 1),
        y = c(0, 0),
        ID = 1:2,
        cohort = c(1, 1),
        doseGrid = 1:2
      ),
      Data(
        x = c(1, 1, 2, 2),
        y = rep(0, 4),
        ID = 1:4,
        cohort = c(1, 1, 2, 2),
        doseGrid = 1:2
      )
    ),
    doses = c(1, 2),
    seed = 123L
  )
  survival <- plot(sims, type = "trialsurvival")
  expect_s3_class(survival, "ggplot")
  expect_equal(survival$data$patient, 1:4)
  expect_equal(survival$data$proportion, c(1, 1, 0.5, 0.5))
  expect_equal(survival$scales$get_scales("y")$limits, c(0, 1))
  expect_equal(
    survival$scales$get_scales("y")$labels(c(0, 0.5, 1)),
    c(0, 50, 100)
  )
  expect_equal(survival$scales$get_scales("x")$breaks, c(2L, 4L))
  expect_equal(survival$layers[[1L]]$geom_params$direction, "vh")

  single_trial <- GeneralSimulations(
    data = sims@data[1L],
    doses = sims@doses[1L],
    seed = sims@seed
  )
  expect_equal(
    plot(single_trial, type = "trialsurvival")$data$proportion,
    c(1, 1)
  )

  interval <- plot(sims, type = "trialsurvival", patient_scale = 3L)
  positions <- plot(sims, type = "trialsurvival", patient_scale = c(4L, 2L, 8L))
  expect_equal(interval$scales$get_scales("x")$breaks, 3L)
  expect_equal(positions$scales$get_scales("x")$breaks, c(2L, 4L))
  expect_error(
    plot(sims, type = "trialsurvival", patient_scale = 0),
    "not >= 1",
    fixed = TRUE
  )

  stacked <- plot(sims, type = c("trialsurvival", "trajectory"))
  expect_equal(dim(stacked), c(2, 1))
  expect_equal(stacked$grobs[[1L]]$widths, stacked$grobs[[2L]]$widths)
  side_by_side <- plot(sims, type = c("dosesTried", "trialsurvival"))
  expect_equal(dim(side_by_side), c(1, 2))
})

test_that("trial survival excludes placebo patients", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(0, 1, 1),
        y = rep(0, 3),
        ID = 1:3,
        cohort = c(1, 1, 1),
        doseGrid = 0:2,
        placebo = TRUE
      ),
      Data(
        x = c(0, 1, 1, 0, 2, 2),
        y = rep(0, 6),
        ID = 1:6,
        cohort = c(1, 1, 1, 2, 2, 2),
        doseGrid = 0:2,
        placebo = TRUE
      )
    ),
    doses = c(1, 2),
    seed = 123L
  )
  survival <- plot(sims, type = "trialsurvival")
  expect_equal(survival$data$patient, 1:4)
  expect_equal(survival$data$proportion, c(1, 1, 0.5, 0.5))
  expect_equal(survival$labels$x, "Patient (placebo were excluded)")
  expect_equal(survival$scales$get_scales("x")$breaks, c(2L, 4L))
})

test_that("plot-GeneralSimulations fails gracefully with bad input", {
  mySims <- .DefaultSimulations()

  expect_error(plot(mySims, type = "invalid_type"), "should be one of")
  # The function doesn't error with mixed valid/invalid types, it just filters out invalid ones
  result_mixed <- plot(mySims, type = c("trajectory", "invalid"))
  expect_s3_class(result_mixed, "ggplot")
  expect_error(plot(mySims, type = character(0)), "must be of length")
})

test_that("plot-GeneralSimulations supports log dose axes", {
  mySims <- .DefaultSimulations()

  trajectory <- plot(
    mySims,
    type = "trajectory",
    dose_scale = "log"
  )
  doses_tried <- plot(
    mySims,
    type = "dosesTried",
    dose_scale = "log"
  )

  expect_equal(
    trajectory$scales$get_scales("y")$trans$name,
    "log-10"
  )
  expect_equal(
    trajectory$scales$get_scales("y")$breaks,
    mySims@data[[1L]]@doseGrid
  )
  expect_equal(
    doses_tried$scales$get_scales("x")$trans$name,
    "log-10"
  )
  expect_equal(
    doses_tried$scales$get_scales("x")$breaks,
    mySims@data[[1L]]@doseGrid
  )
})

test_that("doses tried uses lollipops by default", {
  mySims <- .DefaultSimulations()
  result <- plot(mySims, type = "dosesTried")

  expect_s3_class(result$layers[[1L]]$geom, "GeomSegment")
  expect_s3_class(result$layers[[2L]]$geom, "GeomPoint")
  expect_equal(
    result$scales$get_scales("x")$breaks,
    mySims@data[[1L]]@doseGrid
  )
  expect_equal(result$theme$axis.text.x$angle, 45)
})

test_that("doses tried shows pooled patient proportions on a free y-axis", {
  result <- h_plot_doses_tried(
    sim_doses = list(c(1, 1), c(1, 2, 2, 2, 2, 2)),
    dose_grid = 1:2
  )
  plot_data <- ggplot_build(result)$data

  expect_equal(plot_data[[2L]]$y, c(3 / 8, 5 / 8) * 100)
  expect_null(result$coordinates$limits$y)
  expect_lt(max(ggplot_build(result)$layout$panel_params[[1L]]$y.range), 100)
})

test_that("doses tried optionally uses regular axis ticks", {
  mySims <- .DefaultSimulations()
  doses_tried <- plot(
    mySims,
    type = "dosesTried",
    axis_ticks = "regular"
  )
  trajectory <- plot(
    mySims,
    type = "trajectory",
    axis_ticks = "regular"
  )

  expect_null(doses_tried$scales$get_scales("x"))
  expect_equal(doses_tried$theme$axis.text.x$angle, 0)
  expect_null(trajectory$scales$get_scales("y"))
})

test_that("simulation trajectory uses nested blue ranges and a median line", {
  trajectory <- h_plot_simulation_trajectory(
    sim_doses = list(c(1, 2, 3), c(2, 3, 4), c(3, 4, 5)),
    dose_grid = 1:5,
    max_patients = 3L,
    has_placebo = FALSE
  )

  expect_s3_class(trajectory$layers[[1L]]$geom, "GeomRibbon")
  expect_s3_class(trajectory$layers[[2L]]$geom, "GeomRibbon")
  expect_s3_class(trajectory$layers[[3L]]$geom, "GeomLine")
  expect_equal(
    unname(trajectory$scales$get_scales("fill")$palette(2L)),
    c("#C6DBEF", "#6BAED6")
  )
  expect_equal(
    unname(trajectory$scales$get_scales("colour")$palette(1L)),
    "#08519C"
  )

  plot_data <- ggplot_build(trajectory)$data
  expect_equal(plot_data[[1L]]$x, c(1, 2, 3))
  expect_equal(plot_data[[1L]]$ymin, c(1, 2, 3))
  expect_equal(plot_data[[1L]]$ymax, c(3, 4, 5))
  expect_equal(plot_data[[2L]]$ymin, c(1.5, 2.5, 3.5))
  expect_equal(plot_data[[2L]]$ymax, c(2.5, 3.5, 4.5))
  expect_equal(plot_data[[3L]]$y, c(2, 3, 4))
})

test_that("trajectory helper uses exact patient breaks, including a single position", {
  args <- list(
    sim_doses = list(1:6, 2:7),
    dose_grid = 1:7,
    max_patients = 6L,
    has_placebo = FALSE
  )

  single_plot <- do.call(
    h_plot_simulation_trajectory,
    c(args, list(patient_breaks = 2L))
  )
  position_plot <- do.call(
    h_plot_simulation_trajectory,
    c(args, list(patient_breaks = c(1L, 3L, 8L)))
  )

  expect_equal(single_plot$scales$get_scales("x")$breaks, 2L)
  expect_equal(position_plot$scales$get_scales("x")$breaks, c(1L, 3L))
  expect_equal(ggplot_build(single_plot)$data[[1L]]$x, 2)
  expect_equal(ggplot_build(position_plot)$data[[1L]]$x, c(1, 3))
  expect_equal(ggplot_build(single_plot)$data[[3L]]$x, 2)
  expect_equal(ggplot_build(position_plot)$data[[3L]]$x, c(1, 3))
  expect_error(
    do.call(h_plot_simulation_trajectory, c(args, list(patient_breaks = 0))),
    "not >= 1",
    fixed = TRUE
  )
})

test_that("stepped trajectories preserve patient statistics at both ribbon edges", {
  trajectory <- h_plot_simulation_trajectory(
    sim_doses = list(c(1, 2, 4), c(3, 6)),
    dose_grid = 1:6,
    max_patients = 3L,
    has_placebo = FALSE,
    patient_breaks = 3L,
    trajectory_style = "step"
  )
  layers <- ggplot_build(trajectory)$data
  expect_equal(layers[[1L]]$x, c(1, 1, 2, 2, 3, 3))
  expect_equal(layers[[1L]]$ymin, c(1, 1, 1, 2, 2, 4))
  expect_equal(layers[[1L]]$ymax, c(3, 3, 3, 6, 6, 4))
  expect_equal(layers[[2L]]$ymin, c(1.5, 1.5, 1.5, 3, 3, 4))
  expect_equal(layers[[2L]]$ymax, c(2.5, 2.5, 2.5, 5, 5, 4))
  expect_equal(layers[[3L]]$y, c(2, 2, 2, 4, 4, 4))
  expect_equal(trajectory$scales$get_scales("x")$breaks, 3L)
})

test_that("trajectory intervals use cohort boundaries and correct quantiles", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = rep(c(2, 4), each = 3),
        y = rep(0, 6),
        ID = 1:6,
        cohort = rep(1:2, each = 3),
        doseGrid = c(1, 2, 4)
      ),
      Data(
        x = rep(c(1, 2, 4), each = 3),
        y = rep(0, 9),
        ID = 1:9,
        cohort = rep(1:3, each = 3),
        doseGrid = c(1, 2, 4)
      )
    ),
    doses = c(4, 4),
    seed = 123L
  )
  intervals <- plot(sims, type = "trajectory", trajectory_style = "intervals")
  layers <- ggplot_build(intervals)$data
  expect_s3_class(intervals$layers[[1L]]$geom, "GeomLinerange")
  expect_s3_class(intervals$layers[[2L]]$geom, "GeomLinerange")
  expect_s3_class(intervals$layers[[3L]]$geom, "GeomPoint")
  for (layer in layers) {
    expect_equal(layer$x, c(3, 6, 9))
  }
  expect_equal(layers[[1L]]$ymin, c(1, 2, 4))
  expect_equal(layers[[1L]]$ymax, c(2, 4, 4))
  expect_equal(layers[[2L]]$ymin, c(1.25, 2.5, 4))
  expect_equal(layers[[2L]]$ymax, c(1.75, 3.5, 4))
  expect_equal(layers[[3L]]$y, c(1.5, 3, 4))

  positions <- plot(
    sims,
    type = "trajectory",
    trajectory_style = "intervals",
    patient_scale = c(3L, 9L)
  )
  expect_equal(positions$data$patient, c(3L, 9L))
  interval <- plot(
    sims,
    type = "trajectory",
    trajectory_style = "intervals",
    patient_scale = 6L
  )
  expect_equal(interval$data$patient, 6L)
  expect_error(plot(sims, trajectory_style = "unknown"), "should be one of")

  for (style in c("diagonal", "step", "intervals")) {
    expect_no_warning(combined <- plot(sims, trajectory_style = style))
    expect_s3_class(combined, "gtable")
    expect_equal(dim(combined$grobs[[1L]]), c(2, 1))
  }
})

test_that("trajectory intervals use active-treatment cohort boundaries with placebo", {
  sims <- GeneralSimulations(
    data = list(Data(
      x = c(0, 1, 1, 1, 0, 2, 2, 2),
      y = rep(0, 8),
      ID = 1:8,
      cohort = rep(1:2, each = 4),
      doseGrid = 0:2,
      placebo = TRUE
    )),
    doses = 2,
    seed = 123L
  )
  trajectory <- plot(sims, type = "trajectory", trajectory_style = "intervals")
  layers <- ggplot_build(trajectory)$data
  for (layer in layers) {
    expect_equal(layer$x, c(3, 6))
  }
  expect_equal(layers[[2L]]$ymin, c(1, 2))
  expect_equal(layers[[2L]]$ymax, c(1, 2))
})

test_that("doses tried uses equal-width bars and automatically logs clashes", {
  dose_grid <- 2^(-2:4)
  sim_doses <- list(
    c(0.25, 0.5, 1, 2, 4, 8, 16),
    c(0.25, 1, 4, 16)
  )

  automatic <- h_plot_doses_tried(
    sim_doses = sim_doses,
    dose_grid = dose_grid,
    prob_plot_type = "bar"
  )
  automatic_data <- ggplot_build(automatic)$data[[1L]]
  explicit_linear <- h_plot_doses_tried(
    sim_doses = sim_doses,
    dose_grid = dose_grid,
    prob_plot_type = "bar",
    dose_scale = "linear"
  )
  linear_data <- ggplot_build(explicit_linear)$data[[1L]]

  expect_equal(
    automatic$scales$get_scales("x")$trans$name,
    "log-10"
  )
  expect_equal(
    automatic_data$xmax - automatic_data$xmin,
    rep(diff(log10(dose_grid))[1L] / 2, length(dose_grid))
  )
  expect_equal(
    linear_data$xmax - linear_data$xmin,
    rep(min(diff(dose_grid)) / 2, length(dose_grid))
  )
})

test_that("simulation dose plots reject nonpositive doses on log axes", {
  expect_error(
    h_plot_simulation_trajectory(
      sim_doses = list(c(0, 1)),
      dose_grid = c(0, 1),
      max_patients = 2L,
      has_placebo = FALSE,
      dose_scale = "log"
    ),
    "requires all doses to be strictly positive",
    fixed = TRUE
  )
  expect_error(
    h_plot_doses_tried(
      sim_doses = list(c(0, 1)),
      dose_grid = c(0, 1),
      dose_scale = "log"
    ),
    "requires all doses to be strictly positive",
    fixed = TRUE
  )
  expect_error(
    h_plot_doses_tried(
      sim_doses = list(c(0, 0.1, 1, 2)),
      dose_grid = c(0, 0.1, 1, 2),
      prob_plot_type = "bar"
    ),
    "Automatic log scaling for overlapping bars requires all doses",
    fixed = TRUE
  )
})

test_that("specialized simulation plots reject trial survival explicitly", {
  simulations <- list(
    .DefaultDualSimulations(),
    .DefaultPseudoDualSimulations(),
    .DefaultPseudoDualFlexiSimulations()
  )
  for (sims in simulations) {
    message <- paste0(
      "Plot type 'trialsurvival' is not implemented yet for ",
      class(sims)[1L],
      "."
    )
    expect_error(plot(sims, type = "trialsurvival"), message, fixed = TRUE)
    expect_error(
      plot(sims, type = c("trajectory", "trialsurvival")),
      message,
      fixed = TRUE
    )
  }
})

## plot-DualSimulations ----

test_that("plot-DualSimulations works correctly", {
  mySims <- .DefaultDualSimulations()

  # Test plots specific to DualSimulations
  result <- plot(mySims, type = c("trajectory", "sigma2W"))
  expect_s3_class(result, "gtable")
  expect_equal(dim(result), c(2, 1)) # Should have 2 rows, 1 column

  result_rho <- plot(mySims, type = "rho")
  expect_s3_class(result_rho, "ggplot")
  expect_doppel("plot_dualSims_rho", result_rho)
  expect_equal(result_rho$labels$x, "")
  expect_equal(result_rho$labels$y, "Correlation estimates")

  # Test sigma2W plot specifically
  result_sigma2w <- plot(mySims, type = "sigma2W")
  expect_s3_class(result_sigma2w, "ggplot")
  expect_doppel("plot_dualSims_sigma2w", result_sigma2w)
  expect_equal(result_sigma2w$labels$y, "Biomarker variance estimates")
})

## plot-ComboSimulations ----

test_that("plot-ComboSimulations works correctly", {
  mySims <- .DefaultComboSimulations()

  result <- plot(mySims)
  expect_s3_class(result, "gtable")

  result_trajectory <- plot(mySims, type = "trajectory")
  expect_s3_class(result_trajectory, "gtable")

  result_doses <- plot(mySims, type = "dosesTried")
  expect_s3_class(result_doses, "gtable")

  result_2d <- plot(mySims, type = "trajectory2D")
  expect_s3_class(result_2d, "ggplot")
  expect_equal(result_2d$labels$y, mySims@data[[1L]]@drugNames[2L])

  expect_error(plot(mySims, type = "invalid_type"), "should be one of")
})

test_that("plot-ComboSimulations trajectory2D works with 20 simulated trials", {
  skip_on_cran()

  design <- .DefaultDesignCombo()
  # Loosen stopping/recommendation settings so simulated paths contain
  # multiple combination steps and yield visible 2D transitions.
  design@stopping <- StoppingMinPatients(nPatients = 60)
  design@nextBest <- NextBestNCRM(
    target = c(0.1, 0.6),
    overdose = c(0.99, 1),
    max_overdose_prob = 0.999
  )

  true_tox_combo <- function(dose) {
    plogis(-7 + 0.05 * dose[1] + 0.04 * dose[2] + 0.0005 * dose[1] * dose[2])
  }

  sims <- simulate(
    design,
    truth = true_tox_combo,
    nsim = 20,
    seed = 819,
    mcmcOptions = h_get_mcmc_options(samples = 8),
    parallel = FALSE
  )

  n_unique_combos <- sapply(sims@data, function(d) nrow(unique(d@x)))
  expect_true(any(n_unique_combos > 1L))

  result_2d <- plot(sims, type = "trajectory2D")
  expect_s3_class(result_2d, "ggplot")
  expect_doppel("plot_comboSims_trajectory2D_20sims", result_2d)
})

# summary ----

## summary-GeneralSimulations ----

test_that("summary-GeneralSimulations works correctly", {
  mySims <- .DefaultSimulations()
  myTruth <- function(x) plogis(x)

  # Test summary with truth function
  result <- summary(mySims, truth = myTruth)
  expect_s4_class(result, "GeneralSimulationsSummary")

  # Check specific slot values for consistency
  expect_equal(result@target, c(0.2, 0.35))
  expect_equal(result@nsim, length(mySims@data))
  expect_true(is.numeric(result@dose_selected))
  expect_true(is.numeric(result@n_obs))
  expect_true(all(result@prop_dlts >= 0 & result@prop_dlts <= 1))
  expect_true(all(result@mean_tox_risk >= 0 & result@mean_tox_risk <= 1))
  expect_true(result@prop_at_target >= 0 && result@prop_at_target <= 1)
  expect_equal(length(result@dose_selected), result@nsim)

  # Test with custom target interval
  result_custom <- summary(mySims, truth = myTruth, target = c(0.15, 0.25))
  expect_s4_class(result_custom, "GeneralSimulationsSummary")
  expect_equal(result_custom@target, c(0.15, 0.25))
  expect_equal(result_custom@nsim, result@nsim) # Same number of simulations

  # Results may differ due to different target interval (but not guaranteed with all truth functions)
  expect_true(is.numeric(result_custom@prop_at_target))
})

test_that("summary-GeneralSimulations fails gracefully with bad input", {
  mySims <- .DefaultSimulations()
  myTruth <- function(x) plogis(x)

  # Test that missing truth function fails.
  expect_error(summary(mySims), "No truth is stored")

  # Test ranges of target interval errors.
  expect_error(
    summary(mySims, truth = myTruth, target = c(0.5, 0.3)),
    "target[1] < target[2]",
    fixed = TRUE
  )
  expect_error(
    summary(mySims, truth = myTruth, target = c(-0.1, 0.3)),
    "not >= 0"
  )
  expect_error(
    summary(mySims, truth = myTruth, target = c(0.2, 1.1)),
    "not <= 1"
  )
})

# Add regression tests for specific expected values
test_that("summary-GeneralSimulations produces expected values", {
  mySims <- .DefaultSimulations()
  myTruth <- function(x) plogis(x - 3) # Simple truth function

  result <- summary(mySims, truth = myTruth, target = c(0.2, 0.35))

  # These values should remain stable across refactoring
  expect_equal(result@nsim, length(mySims@data))
  expect_true(result@dose_most_selected > 0) # Should select some dose
  expect_true(result@prop_at_target >= 0 && result@prop_at_target <= 1)

  # Check consistency of slot lengths
  expect_equal(length(result@dose_selected), result@nsim)
  expect_equal(length(result@tox_at_doses_selected), result@nsim)
  expect_equal(length(result@n_above_target), result@nsim)
})

test_that("scalar targets use the highest dose at or below the target", {
  trial <- Data(
    x = c(1, 2, 3, 4),
    y = c(0L, 0L, 1L, 1L),
    doseGrid = c(1, 2, 3, 4),
    ID = 1L:4L,
    cohort = 1L:4L
  )
  sims <- GeneralSimulations(
    data = rep(list(trial), 4),
    doses = c(2, 3, NA, 1),
    seed = 1L
  )
  truth <- approxfun(c(1, 2, 3, 4), c(0.1, 0.2, 0.27, 0.4))
  result <- summary(sims, truth = truth, target = 0.26)

  expect_equal(result@true_mtd, 2)
  expect_equal(result@n_above_target, rep(2L, 4))
  expect_equal(result@prop_at_target, 0.25)
  expect_equal(result@target_dose_interval, 2 + 0.06 / 0.07, tolerance = 1e-4)
  expect_equal(result@tox_at_doses_selected, c(0.2, 0.27, NA, 0.1))
  output <- capture.output(report <- show(result))
  expect_true(any(grepl("Target toxicity rate was 26 %", output, fixed = TRUE)))
  expect_true(any(grepl("above target toxicity rate", output, fixed = TRUE)))
  expect_false(any(grepl("target.*interval", output, ignore.case = TRUE)))
  expect_equal(report$tox_at_doses_selected, "19 % (12 %, 26 %)")
  expect_true(any(grepl("True MTD on the dose grid: 2", output, fixed = TRUE)))

  # A dose exactly at the target qualifies as the true MTD.
  exact <- summary(sims, truth = truth, target = 0.27)
  expect_equal(exact@true_mtd, 3)
  expect_equal(exact@n_above_target, rep(1L, 4))
  expect_equal(exact@prop_at_target, 0.25)

  no_mtd <- summary(sims, truth = truth, target = 0.09)
  expect_length(no_mtd@true_mtd, 0L)
  expect_equal(no_mtd@prop_at_target, 0.25)
  expect_s3_class(plot(no_mtd, type = "doseSelected"), "ggplot")

  all_safe <- summary(sims, truth = truth, target = 0.5)
  expect_equal(all_safe@true_mtd, 4)
  expect_equal(all_safe@n_above_target, rep(0L, 4))
  expect_equal(all_safe@prop_at_target, 0)
  expect_true(is.na(all_safe@target_dose_interval))
})

## summary-Simulations ----

test_that("summary-Simulations works correctly", {
  mySims <- .DefaultSimulations()
  myTruth <- plogis

  result <- summary(mySims, truth = myTruth)
  expect_s4_class(result, "SimulationsSummary")
  expect_snap(result)

  # Check that it has additional slots compared to GeneralSimulationsSummary
  expect_true("fit_at_dose_most_selected" %in% slotNames(result))
  expect_true("mean_fit" %in% slotNames(result))
  expect_true("stop_report" %in% slotNames(result))
  expect_true("additional_stats" %in% slotNames(result))
  expect_true("overdose_prob" %in% slotNames(result))

  # Check specific slot values
  expect_true(is.numeric(result@fit_at_dose_most_selected))
  expect_equal(length(result@fit_at_dose_most_selected), result@nsim)
  expect_true(all(
    result@fit_at_dose_most_selected >= 0 &
      result@fit_at_dose_most_selected <= 1
  ))

  # Check mean_fit structure
  expect_true(is.list(result@mean_fit))
  expect_true("truth" %in% names(result@mean_fit))
  expect_true("average" %in% names(result@mean_fit))
  expect_true("lower" %in% names(result@mean_fit))
  expect_true("upper" %in% names(result@mean_fit))
  expect_equal(length(result@mean_fit$truth), length(result@dose_grid))
  expect_equal(result@overdose_prob, mySims@overdose_prob)
})

test_that("summary-Simulations conditions overdose probabilities on recommendations", {
  mySims <- .DefaultSimulations()
  mySims@data <- rep(mySims@data, 2L)
  mySims@doses <- c(mySims@doses, NA_real_)
  mySims@fit <- rep(mySims@fit, 2L)
  mySims@stop_reasons <- rep(mySims@stop_reasons, 2L)
  mySims@stop_report <- mySims@stop_report[rep(1L, 2L), , drop = FALSE]
  mySims@overdose_prob <- c(0.2, NA_real_)

  result <- summary(mySims, truth = plogis)

  expect_equal(result@overdose_prob, 0.2)
  expect_output(
    show(result),
    "Overdose probability at selected dose : mean 20 %"
  )
})

## summary-DualSimulations ----

test_that("summary-DualSimulations works correctly", {
  mySims <- .DefaultDualSimulations()
  myTruthTox <- function(dose) pnorm((dose - 60) / 10)
  myTruthBio <- function(dose) {
    pmax(0.1, pmin(0.95, 0.2 + 0.6 * (dose / 100)^0.5))
  }

  result <- summary(mySims, trueTox = myTruthTox, trueBiomarker = myTruthBio)
  expect_s4_class(result, "DualSimulationsSummary")
  expect_snap(result)

  # Check dual-specific slots
  expect_true("biomarker_fit_at_dose_most_selected" %in% slotNames(result))
  expect_true("mean_biomarker_fit" %in% slotNames(result))

  # Check biomarker fit values
  expect_true(is.numeric(result@biomarker_fit_at_dose_most_selected))
  expect_equal(length(result@biomarker_fit_at_dose_most_selected), result@nsim)

  # Check mean_biomarker_fit structure
  expect_true(is.list(result@mean_biomarker_fit))
  expect_true("truth" %in% names(result@mean_biomarker_fit))
  expect_true("average" %in% names(result@mean_biomarker_fit))
  expect_true("lower" %in% names(result@mean_biomarker_fit))
  expect_true("upper" %in% names(result@mean_biomarker_fit))
  expect_equal(
    length(result@mean_biomarker_fit$truth),
    length(result@dose_grid)
  )

  # Check that it inherits from SimulationsSummary
  expect_true("fit_at_dose_most_selected" %in% slotNames(result))
  expect_true("mean_fit" %in% slotNames(result))
})

## summary-ComboSimulations ----

test_that("summary-ComboSimulations works correctly", {
  mySims <- .DefaultComboSimulations()
  myTruth <- function(dose) {
    if (is.matrix(dose)) {
      plogis((dose[, 1] + dose[, 2] - 40) / 20)
    } else {
      plogis((dose[1] + dose[2] - 40) / 20)
    }
  }

  expect_error(summary(mySims), "No truth is stored")
  mySims@truth <- myTruth
  result <- summary(mySims)
  expect_s4_class(result, "ComboSimulationsSummary")
  expect_equal(result@nsim, length(mySims@data))
  expect_equal(nrow(result@dose_selected), result@nsim)
  expect_equal(ncol(result@dose_selected), 2)
  expect_equal(length(result@n_obs), result@nsim)
  expect_equal(length(result@prop_dlts), result@nsim)

  result_truth <- summary(mySims, truth = myTruth, target = c(0.2, 0.35))
  expect_s4_class(result_truth, "ComboSimulationsSummary")
  expect_equal(length(result_truth@tox_at_doses_selected), result_truth@nsim)
  expect_true(
    result_truth@prop_at_target >= 0 && result_truth@prop_at_target <= 1
  )
})

test_that("summary-ComboSimulations handles all-NA dose recommendations", {
  mySims <- .DefaultComboSimulations()
  mySims@doses[,] <- NA_real_
  myTruth <- function(dose) {
    if (is.matrix(dose)) {
      plogis((dose[, 1] + dose[, 2] - 40) / 20)
    } else {
      plogis((dose[1] + dose[2] - 40) / 20)
    }
  }

  result <- summary(mySims, truth = myTruth, target = c(0.2, 0.35))

  expect_s4_class(result, "ComboSimulationsSummary")
  expect_equal(nrow(result@dose_selected), result@nsim)
  expect_equal(ncol(result@dose_selected), 2)
  expect_equal(
    result@dose_selected,
    matrix(
      0,
      nrow = result@nsim,
      ncol = 2,
      dimnames = list(NULL, c("drug1", "drug2"))
    )
  )
  expect_equal(result@dose_most_selected, c(0, 0))
  expect_true(is.na(result@obs_tox_rate_at_dose_most_selected))
  expect_length(result@tox_at_doses_selected, result@nsim)
  expect_equal(result@tox_at_doses_selected, rep(myTruth(c(0, 0)), result@nsim))
  expect_equal(result@prop_at_target, 0)
})

# Report ----

test_that("Report class can be initialized", {
  # Create a simple test object
  test_obj <- new(
    "GeneralSimulationsSummary",
    target = c(0.2, 0.35),
    target_dose_interval = c(50, 100),
    nsim = 10L,
    prop_dlts = rep(0.25, 10),
    mean_tox_risk = rep(0.3, 10),
    dose_selected = rep(75, 10),
    dose_most_selected = 75,
    obs_tox_rate_at_dose_most_selected = 0.28,
    n_obs = rep(20L, 10),
    n_above_target = rep(2L, 10),
    tox_at_doses_selected = rep(0.32, 10),
    prop_at_target = 0.8,
    dose_grid = seq(25, 300, 25),
    placebo = FALSE
  )

  # Create Report object
  r <- Report$new(
    object = test_obj,
    df = as.data.frame(matrix(nrow = 1, ncol = 0)),
    dfNames = character()
  )

  expect_s4_class(r, "Report")
  expect_true(is(r$object, "GeneralSimulationsSummary"))
  expect_true(is.data.frame(r$df))
  expect_equal(nrow(r$df), 1)
  expect_equal(ncol(r$df), 0)
  expect_equal(length(r$dfNames), 0)
})

test_that("Report$dfSave adds columns correctly", {
  test_obj <- new(
    "GeneralSimulationsSummary",
    target = c(0.2, 0.35),
    target_dose_interval = c(50, 100),
    nsim = 10L,
    prop_dlts = rep(0.25, 10),
    mean_tox_risk = rep(0.3, 10),
    dose_selected = rep(75, 10),
    dose_most_selected = 75,
    obs_tox_rate_at_dose_most_selected = 0.28,
    n_obs = rep(20L, 10),
    n_above_target = rep(2L, 10),
    tox_at_doses_selected = rep(0.32, 10),
    prop_at_target = 0.8,
    dose_grid = seq(25, 300, 25),
    placebo = FALSE
  )

  r <- Report$new(
    object = test_obj,
    df = as.data.frame(matrix(nrow = 1, ncol = 0)),
    dfNames = character()
  )

  # Save first value
  result1 <- r$dfSave(10, "nsim")
  expect_equal(result1, 10)
  expect_equal(ncol(r$df), 1)
  expect_equal(r$dfNames, "nsim")

  # Save second value
  result2 <- r$dfSave(0.8, "prop_at_target")
  expect_equal(result2, 0.8)
  expect_equal(ncol(r$df), 2)
  expect_equal(r$dfNames, c("nsim", "prop_at_target"))
})

test_that("Report$report generates correct output with percentages", {
  test_obj <- new(
    "GeneralSimulationsSummary",
    target = c(0.2, 0.35),
    target_dose_interval = c(50, 100),
    nsim = 10L,
    prop_dlts = rep(0.25, 10),
    mean_tox_risk = rep(0.3, 10),
    dose_selected = rep(75, 10),
    dose_most_selected = 75,
    obs_tox_rate_at_dose_most_selected = 0.28,
    n_obs = rep(20L, 10),
    n_above_target = rep(2L, 10),
    tox_at_doses_selected = rep(0.32, 10),
    prop_at_target = 0.8,
    dose_grid = seq(25, 300, 25),
    placebo = FALSE
  )

  r <- Report$new(
    object = test_obj,
    df = as.data.frame(matrix(nrow = 1, ncol = 0)),
    dfNames = character()
  )

  # Capture output
  output <- capture.output(
    r$report("prop_dlts", "Proportion of DLTs", percent = TRUE, digits = 1)
  )

  expect_true(any(grepl("Proportion of DLTs", output)))
  expect_true(any(grepl("25", output))) # Should show 25% (0.25 * 100)
  expect_equal(ncol(r$df), 1)
  expect_equal(r$dfNames, "prop_dlts")
})

test_that("Report$report generates correct output without percentages", {
  test_obj <- new(
    "GeneralSimulationsSummary",
    target = c(0.2, 0.35),
    target_dose_interval = c(50, 100),
    nsim = 10L,
    prop_dlts = rep(0.25, 10),
    mean_tox_risk = rep(0.3, 10),
    dose_selected = rep(75, 10),
    dose_most_selected = 75,
    obs_tox_rate_at_dose_most_selected = 0.28,
    n_obs = rep(20L, 10),
    n_above_target = rep(2L, 10),
    tox_at_doses_selected = rep(0.32, 10),
    prop_at_target = 0.8,
    dose_grid = seq(25, 300, 25),
    placebo = FALSE
  )

  r <- Report$new(
    object = test_obj,
    df = as.data.frame(matrix(nrow = 1, ncol = 0)),
    dfNames = character()
  )

  # Capture output
  output <- capture.output(
    r$report("n_obs", "Number of observations", percent = FALSE, digits = 0)
  )

  expect_true(any(grepl("Number of observations", output)))
  expect_true(any(grepl("20", output))) # Should show 20 (not 2000%)
  expect_false(any(grepl("%", output))) # Should not contain %
})

test_that("Report$report respects custom quantiles", {
  test_obj <- new(
    "GeneralSimulationsSummary",
    target = c(0.2, 0.35),
    target_dose_interval = c(50, 100),
    nsim = 10L,
    prop_dlts = seq(0.1, 0.5, length.out = 10),
    mean_tox_risk = rep(0.3, 10),
    dose_selected = rep(75, 10),
    dose_most_selected = 75,
    obs_tox_rate_at_dose_most_selected = 0.28,
    n_obs = rep(20L, 10),
    n_above_target = rep(2L, 10),
    tox_at_doses_selected = rep(0.32, 10),
    prop_at_target = 0.8,
    dose_grid = seq(25, 300, 25),
    placebo = FALSE
  )

  r <- Report$new(
    object = test_obj,
    df = as.data.frame(matrix(nrow = 1, ncol = 0)),
    dfNames = character()
  )

  # Capture output with custom quantiles
  output <- capture.output(
    r$report(
      "prop_dlts",
      "Proportion of DLTs",
      percent = TRUE,
      digits = 1,
      quantiles = c(0.25, 0.75)
    )
  )

  expect_true(any(grepl("Proportion of DLTs", output)))
  # Should contain quantile values
  expect_true(any(grepl("\\(", output)))
  expect_true(any(grepl(",", output)))
})

# show ----

## show-GeneralSimulations ----

test_that("show-GeneralSimulations works correctly", {
  mySims <- .DefaultSimulations()

  # Test that show method works (produces output)
  expect_output(show(mySims))

  # Show methods should print something
  result <- capture.output(show(mySims))
  expect_true(length(result) > 0)
  expect_snap(show(mySims))
})

## show-ComboSimulations ----

test_that("show-ComboSimulations works correctly", {
  mySims <- .DefaultComboSimulations()

  expect_output(show(mySims))

  result <- capture.output(show(mySims))
  expect_true(length(result) > 0)
})

## show-ComboSimulationsSummary ----

test_that("show-ComboSimulationsSummary works correctly", {
  mySims <- .DefaultComboSimulations()
  myTruth <- function(dose) {
    if (is.matrix(dose)) {
      plogis((dose[, 1] + dose[, 2] - 40) / 20)
    } else {
      plogis((dose[1] + dose[2] - 40) / 20)
    }
  }

  simSummary <- summary(mySims, truth = myTruth)

  expect_output(show(simSummary))
  result <- capture.output(show(simSummary))
  expect_true(length(result) > 0)
  expect_true(any(grepl("combination simulations", result)))
})

## show-GeneralSimulationsSummary ----

test_that("show-GeneralSimulationsSummary works correctly", {
  # Create simulation and summary.
  emptydata <- Data(doseGrid = c(1, 3, 5, 10, 15, 20, 25))
  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  design <- Design(
    model = model,
    nextBest = NextBestNCRM(
      target = c(0.2, 0.35),
      overdose = c(0.35, 1),
      max_overdose_prob = 0.25
    ),
    stopping = StoppingMinPatients(nPatients = 6),
    increments = IncrementsRelative(
      intervals = c(0, 20),
      increments = c(1, 0.33)
    ),
    cohort_size = CohortSizeConst(size = 3),
    data = emptydata,
    startingDose = 3
  )

  myTruth <- probFunction(model, alpha0 = 7, alpha1 = 8)
  options <- McmcOptions(
    burnin = 10,
    step = 2,
    samples = 20,
    rng_kind = "Mersenne-Twister",
    rng_seed = 123
  )

  mySims <- simulate(
    design,
    args = NULL,
    truth = myTruth,
    nsim = 2,
    seed = 819,
    mcmcOptions = options,
    parallel = FALSE
  )
  simSummary <- summary(mySims, truth = myTruth)

  # Test that show method works (produces output)
  expect_output(show(simSummary))

  # Show methods should print something
  result <- capture.output(show(simSummary))
  expect_true(length(result) > 0)
  expect_snap(show(simSummary))
})

## show-SimulationsSummary ----

test_that("show-SimulationsSummary works correctly with backfill cohorts", {
  skip_on_cran()

  emptydata <- Data(doseGrid = c(1, 3, 5, 10, 15, 20, 25))
  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  design <- Design(
    model = model,
    nextBest = NextBestNCRM(
      target = c(0.2, 0.35),
      overdose = c(0.35, 1),
      max_overdose_prob = 0.25
    ),
    stopping = StoppingMinPatients(nPatients = 20),
    increments = IncrementsRelative(
      intervals = c(0, 20),
      increments = c(1, 0.33)
    ),
    cohort_size = CohortSizeConst(size = 3),
    data = emptydata,
    startingDose = 3,
    backfill = Backfill(
      opening = OpeningMinDose(min_dose = 5),
      max_size = 10
    )
  )

  myTruth <- probFunction(model, alpha0 = -1, alpha1 = 2)
  options <- McmcOptions(
    burnin = 10,
    step = 2,
    samples = 20,
    rng_kind = "Mersenne-Twister",
    rng_seed = 123
  )

  mySims <- simulate(
    design,
    args = NULL,
    truth = myTruth,
    nsim = 2,
    seed = 819,
    mcmcOptions = options,
    parallel = FALSE
  )
  simSummary <- summary(mySims, truth = myTruth)

  # Test that show method works (produces output)
  expect_output(show(simSummary))

  # Show methods should print something
  result <- capture.output(show(simSummary))
  expect_true(length(result) > 0)
  expect_snap(show(simSummary))
})

## show-DualSimulationsSummary ----

test_that("show-DualSimulationsSummary works correctly", {
  mySims <- .DefaultDualSimulations()
  myTruthTox <- function(dose) pnorm((dose - 60) / 10)
  myTruthBio <- function(dose) {
    pmax(0.1, pmin(0.95, 0.2 + 0.6 * (dose / 100)^0.5))
  }

  simSummary <- summary(
    mySims,
    trueTox = myTruthTox,
    trueBiomarker = myTruthBio
  )

  # Test that show method works (produces output)
  expect_output(show(simSummary))

  # Show methods should print something
  result <- capture.output(show(simSummary))
  expect_true(length(result) > 0)
  expect_snap(show(simSummary))

  # Check for specific content in the output
  expect_true(any(grepl("Summary of.*simulations", result)))
  expect_true(any(grepl("Target toxicity interval", result)))
  expect_true(any(grepl("biomarker", result, ignore.case = TRUE)))
  expect_true(any(grepl("Number of patients", result)))
  expect_true(any(grepl("Doses selected", result)))
})

# plot summary objects ----

## plot-GeneralSimulationsSummary ----

test_that("plot-GeneralSimulationsSummary works correctly", {
  skip_on_cran()

  emptydata <- Data(doseGrid = c(1, 3, 5, 10, 15, 20, 25))
  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  design <- Design(
    model = model,
    nextBest = NextBestNCRM(
      target = c(0.2, 0.35),
      overdose = c(0.35, 1),
      max_overdose_prob = 0.25
    ),
    stopping = StoppingMinPatients(nPatients = 6),
    increments = IncrementsRelative(
      intervals = c(0, 20),
      increments = c(1, 0.33)
    ),
    cohort_size = CohortSizeConst(size = 3),
    data = emptydata,
    startingDose = 3
  )

  myTruth <- probFunction(model, alpha0 = 7, alpha1 = 8)
  options <- McmcOptions(
    burnin = 10,
    step = 2,
    samples = 20,
    rng_kind = "Mersenne-Twister",
    rng_seed = 123
  )

  mySims <- simulate(
    design,
    args = NULL,
    truth = myTruth,
    nsim = 3,
    seed = 819,
    mcmcOptions = options,
    parallel = FALSE
  )
  simSummary <- summary(mySims, truth = myTruth)

  # Test different plot types
  true_tox <- myTruth(emptydata@doseGrid)
  expected_true_mtd <- emptydata@doseGrid[
    true_tox >= simSummary@target[1L] & true_tox <= simSummary@target[2L]
  ]
  result_n_obs <- plot(simSummary, type = "nObs")
  expect_s3_class(result_n_obs, "ggplot")
  expect_doppel("plot_generalSimsSummary_nObs", result_n_obs)

  result_dose_selected <- plot(simSummary, type = "doseSelected")
  expect_s3_class(result_dose_selected, "ggplot")
  expect_true(result_dose_selected$scales$get_scales("x")$is_discrete())
  expect_identical(result_dose_selected$layers[[2L]]$aes_params$colour, "red")
  expect_equal(
    unname(result_dose_selected$scales$get_scales("shape")$palette(1L)),
    25
  )
  expect_equal(
    result_dose_selected$layers[[2L]]$data$dose,
    as.character(expected_true_mtd)
  )
  expect_length(result_dose_selected$layers, 2L)
  expect_true(result_dose_selected$layers[[2L]]$show.legend)
  true_mtd_percent <- 100 *
    mean(simSummary@dose_selected %in% expected_true_mtd)
  expect_true(
    result_dose_selected$layers[[2L]]$data$height > true_mtd_percent
  )

  result_without_legend <- plot(
    simSummary,
    type = "doseSelected",
    true_mtd_legend = FALSE
  )
  expect_false(result_without_legend$layers[[2L]]$show.legend)

  multiple_summary <- summary(
    mySims,
    truth = myTruth,
    target = c(0.02, 0.3)
  )
  expect_equal(multiple_summary@true_mtd, c(15, 20))
  multiple_plot <- plot(multiple_summary, type = "doseSelected")
  expect_equal(multiple_plot$layers[[2L]]$data$dose, c("15", "20"))

  result_prop_dlts <- plot(simSummary, type = "propDLTs")
  expect_s3_class(result_prop_dlts, "ggplot")
  expect_s3_class(result_prop_dlts$layers[[1L]]$stat, "StatBin")

  result_n_above_target <- plot(simSummary, type = "nAboveTarget")
  expect_s3_class(result_n_above_target, "ggplot")
  expect_doppel("plot_generalSimsSummary_nAboveTarget", result_n_above_target)

  # Test multiple plot types
  result_multiple <- plot(simSummary, type = c("nObs", "doseSelected"))
  expect_s3_class(result_multiple, "gtable")
})

## plot-SimulationsSummary ----

test_that("plot-SimulationsSummary shows representative MTD selections", {
  sim_summary <- new(
    "SimulationsSummary",
    dose_selected = rep(
      c(1, 3, 5, 10, 15, 20, 25),
      times = c(2, 8, 20, 35, 22, 10, 3)
    ),
    placebo = FALSE
  )

  mtd_plot <- plot(sim_summary, type = "doseSelected")

  axis <- mtd_plot$scales$get_scales("y")
  expect_equal(axis$limits, c(0, 100))
  expect_equal(axis$get_labels(c(0, 10, 100)), c("0", "10", "100"))
  sim_summary@dose_selected <- rep(1, 10)
  sim_summary@true_mtd <- 1
  marked <- ggplot_build(plot(sim_summary, type = "doseSelected"))
  expect_equal(marked$data[[1]]$y, 100)
  expect_equal(marked$data[[2]]$y, 105)

  expect_true(mtd_plot$scales$get_scales("x")$is_discrete())
  expect_equal(mtd_plot$theme$axis.text.x$angle, 45)
  expect_doppel(
    "plot-simulations-summary-dose-selected-representative",
    mtd_plot
  )

  unrotated_mtd_plot <- plot(
    sim_summary,
    type = "doseSelected",
    axis_text_angle = 0
  )
  expect_equal(unrotated_mtd_plot$theme$axis.text.x$angle, 0)
  expect_equal(unrotated_mtd_plot$theme$axis.text.x$hjust, 0.5)
})

test_that("plot-SimulationsSummary shows representative DLT proportions", {
  sim_summary <- new(
    "SimulationsSummary",
    prop_dlts = rep(
      c(0, 1 / 12, 2 / 12, 3 / 12, 4 / 12, 5 / 12),
      times = c(3, 16, 28, 25, 18, 10)
    ),
    placebo = FALSE
  )

  dlt_plot <- plot(sim_summary, type = "propDLTs")

  expect_s3_class(dlt_plot$layers[[1L]]$stat, "StatBin")
  expect_doppel("plot-simulations-summary-prop-dlts-representative", dlt_plot)
})

test_that("plot-PseudoSimulationsSummary shows representative DLE proportions", {
  pseudo_summary <- new(
    "PseudoSimulationsSummary",
    prop_dle = rep(
      c(0, 1 / 8, 2 / 8, 3 / 8, 4 / 8, 5 / 8, 6 / 8),
      times = c(2, 10, 24, 30, 20, 10, 4)
    )
  )

  dle_plot <- plot(pseudo_summary, type = "propDLE")

  expect_s3_class(dle_plot$layers[[1L]]$stat, "StatBin")
  expect_doppel(
    "plot-pseudo-simulations-summary-prop-dle-representative",
    dle_plot
  )
})

test_that("plot-SimulationsSummary shows the corrected summary dashboard", {
  sim_summary <- new(
    "SimulationsSummary",
    n_obs = as.integer(rep(
      c(3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36, 39, 42, 45, 48, 51, 54),
      times = c(2, 3, 2, 4, 3, 6, 5, 13, 8, 8, 14, 10, 8, 3, 2, 5, 1, 1)
    )),
    dose_selected = rep(
      c(0.001, 0.01, 0.05, 0.15, 0.5, 1, 2, 4, 8, 16),
      times = c(2, 5, 9, 18, 24, 19, 12, 7, 3, 1)
    ),
    prop_dlts = c(
      rep(0, 4),
      rep(1 / 12, 10),
      rep(2 / 12, 17),
      rep(3 / 12, 24),
      rep(4 / 12, 20),
      rep(5 / 12, 14),
      rep(6 / 12, 8),
      rep(7 / 12, 3)
    ),
    n_above_target = as.integer(rep(c(0, 3, 6), times = c(91, 7, 2))),
    placebo = FALSE
  )

  summary_dashboard <- plot(
    sim_summary,
    type = c("nObs", "doseSelected", "propDLTs", "nAboveTarget")
  )

  expect_s3_class(summary_dashboard, "gtable")
  expect_doppel("plot-simulations-summary-dashboard", summary_dashboard)
})

test_that("plot-SimulationsSummary works correctly", {
  skip_on_cran()

  emptydata <- Data(doseGrid = c(1, 3, 5, 10, 15, 20, 25))
  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  design <- Design(
    model = model,
    nextBest = NextBestNCRM(
      target = c(0.2, 0.35),
      overdose = c(0.35, 1),
      max_overdose_prob = 0.25
    ),
    stopping = StoppingMinPatients(nPatients = 6),
    increments = IncrementsRelative(
      intervals = c(0, 20),
      increments = c(1, 0.33)
    ),
    cohort_size = CohortSizeConst(size = 3),
    data = emptydata,
    startingDose = 3
  )

  myTruth <- probFunction(model, alpha0 = 7, alpha1 = 8)
  options <- McmcOptions(
    burnin = 10,
    step = 2,
    samples = 20,
    rng_kind = "Mersenne-Twister",
    rng_seed = 123
  )

  mySims <- simulate(
    design,
    args = NULL,
    truth = myTruth,
    nsim = 3,
    seed = 819,
    mcmcOptions = options,
    parallel = FALSE
  )
  simSummary <- summary(mySims, truth = myTruth)

  # Test meanFit plot (specific to SimulationsSummary)
  result_mean_fit <- plot(simSummary, type = "meanFit")
  expect_s3_class(result_mean_fit, "ggplot")
  expect_null(result_mean_fit$scales$get_scales("linetype")$name)
  expect_null(result_mean_fit$scales$get_scales("colour")$name)
  expect_null(result_mean_fit$scales$get_scales("fill")$name)
  expect_s3_class(result_mean_fit$layers[[1L]]$geom, "GeomRect")
  expect_equal(result_mean_fit$layers[[1L]]$data$ymin, 20)
  expect_equal(result_mean_fit$layers[[1L]]$data$ymax, 35)
  expect_identical(
    result_mean_fit$scales$get_scales("fill")$guide$params$order,
    1L
  )
  expect_identical(result_mean_fit$guides$guides$linetype$params$order, 2L)
  expect_identical(result_mean_fit$guides$guides$colour$params$order, 2L)
  expect_doppel("plot_simSimsSummary_meanFit", result_mean_fit)

  # Test combination with general plots
  result_multiple <- plot(simSummary, type = c("meanFit", "nObs"))
  expect_s3_class(result_multiple, "gtable")

  result_with_mtd_legend <- plot(
    simSummary,
    type = c("meanFit", "doseSelected")
  )
  expect_s3_class(result_with_mtd_legend, "gtable")
})

test_that("plot-SimulationsSummary shows a scalar toxicity target", {
  sim_summary <- new(
    "SimulationsSummary",
    target = 0.25,
    dose_grid = c(1, 2),
    mean_fit = list(
      truth = c(0.1, 0.3),
      mean = c(0.12, 0.28),
      lower = c(0.05, 0.15),
      upper = c(0.2, 0.4)
    ),
    placebo = FALSE
  )

  mean_fit_plot <- plot(sim_summary, type = "meanFit")

  expect_s3_class(mean_fit_plot$layers[[1L]]$geom, "GeomHline")
  expect_equal(mean_fit_plot$layers[[1L]]$data$yintercept, 25)
  expect_equal(mean_fit_plot$layers[[1L]]$data$target, "Target toxicity")
  expect_identical(
    unname(mean_fit_plot$scales$get_scales("linetype")$palette(4L)[4L]),
    3
  )
})

## plot-DualSimulationsSummary ----

test_that("plot-DualSimulationsSummary works correctly", {
  mySims <- .DefaultDualSimulations()
  myTruthTox <- function(dose) pnorm((dose - 60) / 10)
  myTruthBio <- function(dose) {
    pmax(0.1, pmin(0.95, 0.2 + 0.6 * (dose / 100)^0.5))
  }

  simSummary <- summary(
    mySims,
    trueTox = myTruthTox,
    trueBiomarker = myTruthBio
  )

  # Test meanBiomarkerFit plot (specific to DualSimulationsSummary)
  result_mean_bio_fit <- plot(simSummary, type = "meanBiomarkerFit")
  expect_s3_class(result_mean_bio_fit, "ggplot")
  expect_doppel("plot_dualSimsSummary_meanBiomarkerFit", result_mean_bio_fit)
  expect_equal(result_mean_bio_fit$labels$x, "Dose level")
  expect_equal(result_mean_bio_fit$labels$y, "Biomarker level")

  # Check that plot has the expected structure
  expect_true(length(result_mean_bio_fit$layers) > 0)
  expect_equal(length(simSummary@dose_grid), length(simSummary@dose_grid))

  # Test combination with other plots
  result_multiple <- plot(simSummary, type = c("meanBiomarkerFit", "meanFit"))
  expect_s3_class(result_multiple, "gtable")
  expect_equal(dim(result_multiple), c(2, 1)) # Should have 2 rows, 1 column

  # Test additional dual-specific plot types
  result_n_obs <- plot(simSummary, type = "nObs")
  expect_doppel("plot_dualSimsSummary_nObs", result_n_obs)
  expect_s3_class(result_n_obs, "ggplot")

  result_dose_selected <- plot(simSummary, type = "doseSelected")
  expect_s3_class(result_dose_selected, "ggplot")
  expect_true(result_dose_selected$scales$get_scales("x")$is_discrete())
})

## summary-PseudoSimulations ----

test_that("summary-PseudoSimulations works correctly", {
  # Create pseudo simulation
  emptydata <- Data(doseGrid = seq(25, 300, 25))

  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = emptydata
  )

  design <- TDDesign(
    model = model,
    nextBest = NextBestTD(prob_target_drt = 0.35, prob_target_eot = 0.3),
    stopping = StoppingMinPatients(nPatients = 6),
    increments = IncrementsRelative(intervals = 0, increments = 2),
    cohort_size = CohortSizeConst(size = 3),
    data = emptydata,
    startingDose = 25
  )

  myTruth <- probFunction(model, phi1 = -53.66584, phi2 = 10.50499)
  options <- McmcOptions(
    burnin = 10,
    step = 2,
    samples = 20,
    rng_kind = "Mersenne-Twister",
    rng_seed = 123
  )

  mySims <- simulate(
    design,
    args = NULL,
    truth = myTruth,
    nsim = 2,
    seed = 819,
    parallel = FALSE,
    mcmcOptions = options
  )

  result <- summary(mySims, truth = myTruth)
  expect_snap(result)
  expect_s4_class(result, "PseudoSimulationsSummary")
})

# show-PseudoSimulationsSummary ----

test_that("show-PseudoSimulationsSummary works correctly", {
  pseudo_sims <- .DefaultPseudoSimulations()
  pseudo_summary <- summary(
    pseudo_sims,
    truth = function(x) plogis(-3 + 0.05 * x),
    targetEndOfTrial = 0.3,
    targetDuringTrial = 0.35
  )

  # Test that show method produces output
  expect_output(show(pseudo_summary), "Summary of")
  expect_output(show(pseudo_summary), "simulations")
  expect_output(show(pseudo_summary), "Target probability of DLE")
  expect_output(show(pseudo_summary), "dose level corresponds")
  expect_output(show(pseudo_summary), "Number of patients overall")
  expect_output(show(pseudo_summary), "Number of patients treated above")

  # Test that it returns invisibly a data frame
  result <- capture.output(show_result <- show(pseudo_summary))
  expect_true(is.data.frame(show_result))
  expect_true(ncol(show_result) > 0)
  expect_snap(show(pseudo_summary))
})

test_that("show-PseudoSimulationsSummary produces expected output format", {
  pseudo_sims <- .DefaultPseudoSimulations()
  pseudo_summary <- summary(pseudo_sims, truth = function(x) {
    plogis(-3 + 0.05 * x)
  })

  # Capture the output for detailed testing
  output <- capture.output(show(pseudo_summary))

  # Test specific content patterns
  expect_true(any(grepl("Target probability.*end of a trial.*%", output)))
  expect_true(any(grepl("dose level corresponds.*target.*TDEOT", output)))
  expect_true(any(grepl("TDEOT at dose Grid", output)))
  expect_true(any(grepl("Target.*during a trial.*%", output)))
  expect_true(any(grepl("TDDT at dose Grid", output)))
  expect_true(any(grepl("Number of patients overall", output)))
  expect_true(any(grepl(
    "Number of patients treated above.*end of a trial",
    output
  )))
  expect_true(any(grepl(
    "Number of patients treated above.*during a trial",
    output
  )))
  expect_snap(show(pseudo_summary))
})

# plot-PseudoSimulationsSummary ----

test_that("plot-PseudoSimulationsSummary works correctly", {
  pseudo_sims <- .DefaultPseudoSimulations()
  pseudo_summary <- summary(pseudo_sims, truth = function(x) {
    plogis(-3 + 0.05 * x)
  })

  # Test default plot types
  result <- plot(pseudo_summary)
  expect_s3_class(result, "gtable")
  expect_equal(dim(result)[1], 2) # Should have 2 plots by default

  # Test individual plot types
  result_nobs <- plot(pseudo_summary, type = "nObs")
  expect_s3_class(result_nobs, "ggplot")
  expect_doppel("plot_pseudoSimsSummary_nObs", result_nobs)
  expect_equal(result_nobs$labels$x, "Number of patients in total")

  ## plot-ComboSimulationsSummary ----

  test_that("plot-ComboSimulationsSummary works correctly", {
    mySims <- .DefaultComboSimulations()
    simSummary <- summary(mySims, truth = function(dose) rep(0.3, NROW(dose)))

    result <- plot(simSummary)
    expect_s3_class(result, "gtable")

    resultNObs <- plot(simSummary, type = "nObs")
    expect_s3_class(resultNObs, "ggplot")
    expect_equal(resultNObs$labels$x, "Number of patients in total")

    resultD1 <- plot(simSummary, type = "doseSelectedDrug1")
    expect_s3_class(resultD1, "ggplot")
    expect_equal(resultD1$labels$x, "Selected dose for drug 1")
    expect_true(resultD1$scales$get_scales("x")$is_discrete())

    result_d2 <- plot(simSummary, type = "doseSelectedDrug2")
    expect_s3_class(result_d2, "ggplot")
    expect_equal(result_d2$labels$x, "Selected dose for drug 2")
    expect_true(result_d2$scales$get_scales("x")$is_discrete())

    result_prop <- plot(simSummary, type = "propDLTs")
    expect_s3_class(result_prop, "ggplot")
    expect_equal(result_prop$labels$x, "Proportion of DLTs [%]")
    expect_s3_class(result_prop$layers[[1L]]$stat, "StatBin")
  })

  result_dose <- plot(pseudo_summary, type = "doseSelected")
  expect_s3_class(result_dose, "ggplot")
  expect_equal(result_dose$labels$x, "MTD estimate")
  expect_true(result_dose$scales$get_scales("x")$is_discrete())

  result_prop <- plot(pseudo_summary, type = "propDLE")
  expect_s3_class(result_prop, "ggplot")
  expect_equal(result_prop$labels$x, "Proportion of DLE [%]")
  expect_s3_class(result_prop$layers[[1L]]$stat, "StatBin")

  result_target <- plot(pseudo_summary, type = "nAboveTargetEndOfTrial")
  expect_s3_class(result_target, "ggplot")
  expect_doppel(
    "plot_pseudoSimsSummary_nAboveTargetEndOfTrial",
    result_target
  )
  expect_equal(
    result_target$labels$x,
    "Number of patients above target"
  )

  result_mean <- plot(pseudo_summary, type = "meanFit")
  expect_s3_class(result_mean, "ggplot")
  expect_doppel("plot_pseudoSimsSummary_meanFit", result_mean)
  expect_true(grepl(
    "Probability of DLE [%]",
    result_mean$labels$y,
    fixed = TRUE
  ))
})

test_that("plot-PseudoSimulationsSummary handles multiple types", {
  pseudo_sims <- .DefaultPseudoSimulations()
  pseudo_summary <- summary(pseudo_sims, truth = function(x) {
    plogis(-3 + 0.05 * x)
  })

  # Test multiple specific types
  result_multi <- plot(pseudo_summary, type = c("nObs", "doseSelected"))
  expect_s3_class(result_multi, "gtable")
  expect_equal(dim(result_multi)[1], 2) # Should have 2 plots

  # Test with all types explicitly
  all_types <- c(
    "nObs",
    "doseSelected",
    "propDLE",
    "nAboveTargetEndOfTrial",
    "meanFit"
  )
  result_all <- plot(pseudo_summary, type = all_types)
  expect_s3_class(result_all, "gtable")
  expect_equal(dim(result_all)[1], 2) # Should have 2 plots
})

test_that("plot-PseudoSimulationsSummary fails gracefully with bad input", {
  pseudo_sims <- .DefaultPseudoSimulations()
  pseudo_summary <- summary(pseudo_sims, truth = function(x) {
    plogis(-3 + 0.05 * x)
  })

  expect_error(
    plot(pseudo_summary, type = "invalid_type"),
    "should be one of"
  )
  expect_error(plot(pseudo_summary, type = character(0)), "must be of length")
})

# plot-PseudoDualSimulations ----

test_that("plot-PseudoDualSimulations works correctly", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()

  # Test default plot types
  result <- plot(pseudo_dual_sims)
  expect_s3_class(result, "gtable")

  # Test individual plot types
  result_trajectory <- plot(pseudo_dual_sims, type = "trajectory")
  expect_s3_class(result_trajectory, "ggplot")
  expect_doppel("plot_pseudoDualSims_trajectory", result_trajectory)
  expect_equal(result_trajectory$labels$x, "Patient")
  expect_equal(result_trajectory$labels$y, "Dose Level")

  result_doses <- plot(pseudo_dual_sims, type = "dosesTried")
  expect_s3_class(result_doses, "ggplot")
  expect_doppel("plot_pseudoDualSims_dosesTried", result_doses)
  expect_equal(result_doses$labels$x, "Dose level")
  expect_equal(result_doses$labels$y, "Proportion of patients [%]")

  result_sigma2 <- plot(pseudo_dual_sims, type = "sigma2")
  expect_s3_class(result_sigma2, "ggplot")
  expect_doppel("plot_pseudoDualSims_sigma2", result_sigma2)
  expect_true(grepl(
    "Efficacy variance estimates",
    result_sigma2$labels$y,
    ignore.case = TRUE
  ))
})

test_that("plot-PseudoDualSimulations handles type combinations", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()

  # Test multiple types
  result_multi <- plot(pseudo_dual_sims, type = c("trajectory", "sigma2"))
  expect_s3_class(result_multi, "gtable")

  # Test all available types
  result_all <- plot(
    pseudo_dual_sims,
    type = c("trajectory", "dosesTried", "sigma2")
  )
  expect_s3_class(result_all, "gtable")
})

test_that("plot-PseudoDualSimulations fails gracefully with bad input", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()

  expect_error(
    plot(pseudo_dual_sims, type = "invalid_type"),
    "should be one of"
  )
  expect_error(
    plot(pseudo_dual_sims, type = character(0)),
    "must be of length"
  )
})

# plot-PseudoDualFlexiSimulations ----

test_that("plot-PseudoDualFlexiSimulations works correctly", {
  pseudo_dual_flexi_sims <- .DefaultPseudoDualFlexiSimulations()

  # Test default plot types
  result <- plot(pseudo_dual_flexi_sims)
  expect_s3_class(result, "gtable")

  # Test individual plot types
  result_trajectory <- plot(pseudo_dual_flexi_sims, type = "trajectory")
  expect_s3_class(result_trajectory, "ggplot")
  expect_doppel("plot_pseudoDualFlexiSims_trajectory", result_trajectory)
  expect_equal(result_trajectory$labels$x, "Patient")
  expect_equal(result_trajectory$labels$y, "Dose Level")

  result_doses <- plot(pseudo_dual_flexi_sims, type = "dosesTried")
  expect_s3_class(result_doses, "ggplot")
  expect_doppel("plot_pseudoDualFlexiSims_dosesTried", result_doses)
  expect_equal(result_doses$labels$x, "Dose level")
  expect_equal(result_doses$labels$y, "Proportion of patients [%]")

  result_sigma2 <- plot(pseudo_dual_flexi_sims, type = "sigma2")
  expect_s3_class(result_sigma2, "ggplot")
  expect_doppel("plot_pseudoDualFlexiSims_sigma2", result_sigma2)
  expect_true(grepl(
    "Efficacy variance estimates",
    result_sigma2$labels$y,
    ignore.case = TRUE
  ))

  result_sigma2beta_w <- plot(pseudo_dual_flexi_sims, type = "sigma2betaW")
  expect_s3_class(result_sigma2beta_w, "ggplot")
  expect_doppel("plot_pseudoDualFlexiSims_sigma2betaW", result_sigma2beta_w)
  expect_true(grepl(
    "Random walk model variance estimates",
    result_sigma2beta_w$labels$y,
    ignore.case = TRUE
  ))
})

# summary-PseudoDualSimulations ----

test_that("summary-PseudoDualSimulations works correctly", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()

  # Test basic summary call
  result <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  expect_s4_class(result, "PseudoDualSimulationsSummary")
  expect_snap(result)

  # Test with custom target values
  result_custom <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x,
    targetEndOfTrial = 0.25,
    targetDuringTrial = 0.30
  )

  expect_s4_class(result_custom, "PseudoDualSimulationsSummary")
  expect_equal(result_custom@target_end_of_trial, 0.25)
  expect_snap(result_custom)
})

test_that("summary-PseudoDualSimulations produces expected structure", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()

  result <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  # Test inheritance from parent class
  expect_true(is(result, "PseudoDualSimulationsSummary"))
  expect_true(is(result, "PseudoSimulationsSummary"))
  expect_snap(result)

  # Test that dual-specific slots exist
  expect_true("target_gstar" %in% slotNames(result))
  expect_true("target_gstar_at_dose_grid" %in% slotNames(result))
  expect_true("gstar_summary" %in% slotNames(result))
  expect_true("eff_fit_at_dose_most_selected" %in% slotNames(result))
  expect_true("mean_eff_fit" %in% slotNames(result))
})

# summary-PseudoDualFlexiSimulations ----

test_that("summary-PseudoDualFlexiSimulations works correctly", {
  pseudo_dual_flexi_sims <- .DefaultPseudoDualFlexiSimulations()

  # Test basic summary call
  result <- summary(
    pseudo_dual_flexi_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  expect_s4_class(result, "PseudoDualSimulationsSummary")
  expect_snap(result)

  # Test with custom target values
  result_custom <- summary(
    pseudo_dual_flexi_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x,
    targetEndOfTrial = 0.25,
    targetDuringTrial = 0.30
  )

  expect_s4_class(result_custom, "PseudoDualSimulationsSummary")
  expect_equal(result_custom@target_end_of_trial, 0.25)
  expect_snap(result_custom)
})

# show-PseudoDualSimulationsSummary ----

test_that("show-PseudoDualSimulationsSummary works correctly", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()
  pseudo_dual_summary <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  # Test that show method produces output
  expect_snap(show(pseudo_dual_summary))
  expect_output(show(pseudo_dual_summary), "Target Gstar")
  expect_output(show(pseudo_dual_summary), "maximum gain value")
  expect_output(show(pseudo_dual_summary), "Target Gstar at dose Grid")

  # Test that it calls parent method
  expect_output(show(pseudo_dual_summary), "Summary of")
  expect_output(show(pseudo_dual_summary), "simulations")

  # Test that it returns a data frame invisibly
  result_output <- capture.output(show_result <- show(pseudo_dual_summary))
  expect_true(is.data.frame(show_result))
})

test_that("show-PseudoDualSimulationsSummary includes dual-specific content", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()
  pseudo_dual_summary <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  output <- capture.output(show(pseudo_dual_summary))
  expect_snap(show(pseudo_dual_summary))

  # Test dual-specific content
  expect_true(any(grepl("Target Gstar.*maximum gain value", output)))
  expect_true(any(grepl("Target Gstar at dose Grid", output)))

  # Test that parent content is also included
  expect_true(any(grepl("Target probability of DLE", output)))
  expect_true(any(grepl("Number of patients", output)))
})

# plot-PseudoDualSimulationsSummary ----

test_that("plot-PseudoDualSimulationsSummary works correctly", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()
  pseudo_dual_summary <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  # Test default behavior
  result <- plot(pseudo_dual_summary)
  expect_s3_class(result, "gtable")

  # Test dual-specific plot type
  result_eff <- plot(pseudo_dual_summary, type = "meanEffFit")
  expect_s3_class(result_eff, "ggplot")
  expect_doppel("plot_pseudoDualSimsSummary_meanEffFit", result_eff)
  expect_true(
    grepl("efficacy", result_eff$labels$y, ignore.case = TRUE) ||
      grepl("eff", result_eff$labels$y, ignore.case = TRUE)
  )

  # Test combination with parent types
  result_combo <- plot(pseudo_dual_summary, type = c("nObs", "meanEffFit"))
  expect_s3_class(result_combo, "gtable")
  expect_equal(dim(result_combo)[1], 2)

  # Test all available types
  all_types <- c(
    "nObs",
    "doseSelected",
    "propDLE",
    "nAboveTargetEndOfTrial",
    "meanFit",
    "meanEffFit"
  )
  result_all <- plot(pseudo_dual_summary, type = all_types)
  expect_s3_class(result_all, "gtable")
  expect_equal(dim(result_all)[1], 2)
})

test_that("plot-PseudoDualSimulationsSummary handles edge cases", {
  pseudo_dual_sims <- .DefaultPseudoDualSimulations()
  pseudo_dual_summary <- summary(
    pseudo_dual_sims,
    trueDLE = function(x) plogis(-3 + 0.05 * x),
    trueEff = function(x) 0.2 + 0.004 * x
  )

  # Test error handling
  expect_error(
    plot(pseudo_dual_summary, type = "invalid_type"),
    "should be one of"
  )
  expect_error(
    plot(pseudo_dual_summary, type = character(0)),
    "must be of length"
  )

  # Test single dual-specific type
  result_single <- plot(pseudo_dual_summary, type = "meanEffFit")
  expect_s3_class(result_single, "ggplot")
  expect_doppel("plot_pseudoDualSimsSummary_meanEffFit_single", result_single)
})

test_that("backfill overlays preserve IDs and use conditional group survival", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(1, 2, 1),
        y = rep(0, 3),
        ID = c(1L, 3L, 7L),
        cohort = 1:3,
        backfilled = c(FALSE, FALSE, TRUE),
        doseGrid = 1:2
      ),
      Data(x = 1, y = 0, ID = 1L, cohort = 1L, doseGrid = 1:2)
    ),
    doses = c(2, 1),
    seed = 1L
  )
  pooled <- plot(sims, type = "trialsurvival", include_backfill = "pooled")
  expect_equal(pooled$data$proportion, c(1, 0.5, 0.5))
  excluded <- plot(sims, type = "trialsurvival", include_backfill = "no")
  expect_equal(excluded$data$proportion, c(1, 0.5))
  separate <- plot(sims, type = "trialsurvival", include_backfill = "separate")
  expect_equal(separate$data$patient, c(1L, 2L, 3L, 7L))
  expect_equal(separate$data$proportion, c(1, 0.5, 0.5, 1))
  expect_equal(
    as.character(separate$data$patient_group),
    c(rep("Non-backfill", 3), "Backfill")
  )
  expect_equal(nrow(ggplot2::ggplot_build(separate)$layout$layout), 1L)
  trajectory <- plot(
    sims,
    type = "trajectory",
    include_backfill = "separate",
    trajectory_style = "intervals",
    patient_scale = 1
  )
  expect_equal(trajectory$data$patient, c(1L, 3L, 7L))
  expect_equal(
    as.character(trajectory$data$patient_group),
    c("Non-backfill", "Non-backfill", "Backfill")
  )
  expect_equal(trajectory$data$median, c(1, 2, 1))
  doses <- plot(sims, type = "dosesTried", include_backfill = "separate")
  expect_equal(nrow(ggplot2::ggplot_build(doses)$layout$layout), 1L)
  expect_equal(doses$layers[[1L]]$data$y, c(200 / 3, 100 / 3, 100, 0))
  # Plotting must not mutate the original trial data.
  expect_equal(sims@data[[1L]]@ID, c(1L, 3L, 7L))
  expect_equal(lengths(lapply(sims@data, slot, "x")), c(3L, 1L))
})

test_that("backfill overlays retain placebo ID gaps and handle empty groups", {
  sims <- GeneralSimulations(
    data = list(Data(
      x = c(0, 1, 2),
      y = c(0, 0, 0),
      ID = 1:3,
      cohort = 1:3,
      backfilled = c(FALSE, FALSE, TRUE),
      placebo = TRUE,
      doseGrid = 0:2
    )),
    doses = 2,
    seed = 1L
  )
  p <- plot(
    sims,
    type = "trajectory",
    include_backfill = "separate",
    trajectory_style = "intervals",
    patient_scale = 1
  )
  expect_equal(p$data$patient, c(2L, 3L))
  for (backfill in c(FALSE, TRUE)) {
    sims@data[[1L]]@backfilled[] <- backfill
    p <- plot(
      sims,
      type = "trajectory",
      include_backfill = "separate",
      trajectory_style = "intervals",
      patient_scale = 1
    )
    expect_equal(p$data$patient, c(2L, 3L))
    expect_equal(length(unique(p$data$patient_group)), 1L)
    expect_s3_class(ggplot2::ggplotGrob(p), "gtable")
  }
})

test_that("group survival starts at 100 percent and conditions on enrollment", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(1, 1, 1),
        y = rep(0, 3),
        ID = c(1L, 5L, 6L),
        cohort = 1:3,
        backfilled = c(FALSE, TRUE, TRUE),
        doseGrid = 1:2
      ),
      Data(
        x = c(1, 1, 1),
        y = rep(0, 3),
        ID = c(1L, 9L, 10L),
        cohort = 1:3,
        backfilled = c(FALSE, TRUE, TRUE),
        doseGrid = 1:2
      ),
      Data(x = 1, y = 0, ID = 1L, cohort = 1L, doseGrid = 1:2)
    ),
    doses = rep(1, 3),
    seed = 1L
  )
  p <- plot(sims, type = "trialsurvival", include_backfill = "separate")
  backfill <- p$data[p$data$patient_group == "Backfill", ]
  expect_equal(p$layers[[1L]]$geom_params$direction, "hv")
  expect_equal(backfill$patient, 5:10)
  expect_equal(backfill$proportion, c(1, 1, rep(0.5, 4)))
  # A group that never enrolled has no curve (rather than NaNs or a zero line).
  sims@data <- lapply(sims@data, function(d) {
    d@backfilled[] <- FALSE
    d
  })
  p <- plot(sims, type = "trialsurvival", include_backfill = "separate")
  expect_false(any(p$data$patient_group == "Backfill"))
  expect_s3_class(ggplot2::ggplotGrob(p), "gtable")
})

test_that("separate-number preserves supplied positions across unequal groups", {
  sims <- GeneralSimulations(
    data = list(Data(
      x = rep(1, 8),
      y = rep(0, 8),
      cohort = seq_len(8),
      backfilled = c(rep(FALSE, 2), rep(TRUE, 6)),
      doseGrid = 1:2
    )),
    doses = 1,
    seed = 1L
  )
  for (positions in list(c(3L, 6L), 3L)) {
    trajectory <- plot(
      sims,
      type = "trajectory",
      include_backfill = "separate-number",
      trajectory_style = "intervals",
      patient_scale = positions
    )
    expect_equal(trajectory$data$patient, c(3L, 6L))
    expect_true(all(trajectory$data$patient_group == "Backfill"))
    for (type in c("trajectory", "trialsurvival")) {
      p <- plot(
        sims,
        type = type,
        include_backfill = "separate-number",
        patient_scale = positions
      )
      expect_equal(p$scales$get_scales("x")$breaks, c(3L, 6L))
    }
  }
})

test_that("separate-number counts patients within each group", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(0, 1, 2, 2, 2),
        y = rep(0, 5),
        ID = c(1L, 3L, 7L, 9L, 11L),
        cohort = 1:5,
        backfilled = c(FALSE, FALSE, TRUE, TRUE, TRUE),
        placebo = TRUE,
        doseGrid = 0:2
      ),
      Data(
        x = c(0, 1, 2),
        y = c(0, 0, 0),
        ID = c(1L, 2L, 12L),
        cohort = 1:3,
        backfilled = c(FALSE, FALSE, TRUE),
        placebo = TRUE,
        doseGrid = 0:2
      )
    ),
    doses = c(2, 1),
    seed = 1L
  )
  trajectory <- plot(
    sims,
    type = "trajectory",
    include_backfill = "separate-number",
    trajectory_style = "intervals",
    patient_scale = 1
  )
  expect_equal(trajectory$data$patient, c(1L, 1L, 2L, 3L))
  expect_equal(trajectory$data$median, c(1, 2, 2, 2))
  expect_equal(
    as.character(trajectory$data$patient_group),
    c("Non-backfill", rep("Backfill", 3))
  )
  survival <- plot(
    sims,
    type = "trialsurvival",
    include_backfill = "separate-number"
  )
  expect_equal(survival$data$patient, c(1L, 1L, 2L, 3L))
  expect_equal(survival$data$proportion, c(1, 1, 0.5, 0.5))
  # A larger backfill group must not be clipped by the non-backfill group's limit.
  expect_equal(survival$scales$get_scales("x")$limits, c(1, 3))
  expect_s3_class(ggplot2::ggplotGrob(survival), "gtable")
  dose_plots <- lapply(c("separate", "separate-number"), function(mode) {
    plot(sims, type = "dosesTried", include_backfill = mode)
  })
  expect_equal(
    dose_plots[[1L]]$layers[[1L]]$data,
    dose_plots[[2L]]$layers[[1L]]$data
  )
  expect_equal(sims@data[[1L]]@ID, c(1L, 3L, 7L, 9L, 11L))
  sims@data <- lapply(sims@data, function(d) {
    d@backfilled[] <- FALSE
    d
  })
  survival <- plot(
    sims,
    type = "trialsurvival",
    include_backfill = "separate-number"
  )
  expect_false(any(survival$data$patient_group == "Backfill"))
})

test_that("backfill options preserve defaults and reject invalid values", {
  sims <- .DefaultSimulations()
  for (component in c("trajectory", "trialsurvival", "dosesTried")) {
    default <- ggplot_build(plot(sims, type = component))$data
    pooled <- ggplot_build(plot(
      sims,
      type = component,
      include_backfill = "pooled"
    ))$data
    excluded <- ggplot_build(plot(
      sims,
      type = component,
      include_backfill = "no"
    ))$data
    expect_equal(default, pooled)
    expect_equal(default, excluded)
  }
  expect_error(plot(sims, include_backfill = "invalid"), "should be one of")
})

test_that("group trajectory quantiles use only matching patient positions", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(1, 2, 4, 2),
        y = rep(0, 4),
        ID = c(1L, 3L, 5L, 7L),
        cohort = 1:4,
        backfilled = c(FALSE, FALSE, TRUE, TRUE),
        doseGrid = 1:4
      ),
      Data(
        x = c(1, 3, 2, 4),
        y = rep(0, 4),
        ID = c(1L, 3L, 5L, 7L),
        cohort = 1:4,
        backfilled = c(FALSE, FALSE, TRUE, TRUE),
        doseGrid = 1:4
      )
    ),
    doses = c(2, 4),
    seed = 1L
  )
  for (mode in c("separate", "separate-number")) {
    p <- plot(
      sims,
      type = "trajectory",
      include_backfill = mode,
      trajectory_style = "intervals",
      patient_scale = 1
    )
    backfill <- p$data[p$data$patient_group == "Backfill", ]
    expect_equal(backfill$patient, if (mode == "separate") c(5L, 7L) else 1:2)
    expect_equal(backfill$minimum, c(2, 2))
    expect_equal(backfill$lower_quartile, c(2.5, 2.5))
    expect_equal(backfill$median, c(3, 3))
    expect_equal(backfill$upper_quartile, c(3.5, 3.5))
    expect_equal(backfill$maximum, c(4, 4))
    subset <- plot(
      sims,
      type = "trajectory",
      include_backfill = mode,
      trajectory_style = "intervals",
      patient_scale = c(1, 5)
    )
    expect_true(all(subset$data$patient %in% c(1, 5)))
    # Tick selection must not change the underlying trial-survival values.
    survival <- plot(sims, type = "trialsurvival", include_backfill = mode)
    ticks <- plot(
      sims,
      type = "trialsurvival",
      include_backfill = mode,
      patient_scale = 3
    )
    expect_equal(survival$data, ticks$data)
    for (style in c("diagonal", "step")) {
      p <- plot(
        sims,
        type = "trajectory",
        include_backfill = mode,
        trajectory_style = style,
        patient_scale = 1
      )
      built <- ggplot_build(p)$data[[3L]]
      expect_equal(
        unique(built$linetype[built$group == 1]),
        if (mode == "separate-number") "solid" else 1
      )
      expect_equal(
        unique(built$linetype[built$group == 2]),
        if (mode == "separate-number") "dashed" else 1
      )
    }
    p <- plot(sims, type = "trialsurvival", include_backfill = mode)
    built <- ggplot_build(p)$data[[1L]]
    expect_equal(
      unique(built$linetype[built$group == 2]),
      if (mode == "separate-number") "dashed" else 1
    )
  }
})

test_that("backfill filtering and grouped dose plots use patient proportions", {
  sims <- GeneralSimulations(
    data = list(
      Data(
        x = c(1, 2, 2, 2),
        y = rep(0, 4),
        ID = 1:4,
        cohort = 1:4,
        backfilled = c(FALSE, TRUE, TRUE, TRUE),
        doseGrid = 1:2
      ),
      Data(x = c(1, 1), y = c(0, 0), ID = 1:2, cohort = 1:2, doseGrid = 1:2)
    ),
    doses = c(2, 1),
    seed = 1L
  )
  pooled <- plot(sims, type = "dosesTried", include_backfill = "pooled")
  excluded <- plot(sims, type = "dosesTried", include_backfill = "no")
  expect_equal(pooled$layers[[1L]]$data$y, c(50, 50))
  expect_equal(excluded$layers[[1L]]$data$y, c(100, 0))
  for (mode in c("separate", "separate-number")) {
    for (geometry in c("lollipop", "bar")) {
      for (scale in c("linear", "log")) {
        for (ticks in c("dosegrid", "regular")) {
          p <- plot(
            sims,
            type = "dosesTried",
            include_backfill = mode,
            prob_plot_type = geometry,
            dose_scale = scale,
            axis_ticks = ticks
          )
          built <- ggplot_build(p)$data[[1L]]
          proportions <- if (geometry == "lollipop") {
            built$yend
          } else if ("y" %in% names(built)) {
            built$y
          } else {
            built$ymax
          }
          expect_equal(proportions, c(100, 0, 0, 100))
          expect_equal(length(unique(built$colour)), 2L)
        }
      }
    }
    expect_s3_class(plot(sims, include_backfill = mode), "gtable")
  }
})

test_that("interval target success includes both boundaries and requires a recommendation", {
  trial <- Data(x = 1, y = 0, doseGrid = c(1, 2, 3), ID = 1L, cohort = 1L)
  truth <- approxfun(c(0, 1, 2, 3), c(0.25, 0.2, 0.35, 0.5))
  sims <- GeneralSimulations(
    data = rep(list(trial), 4L),
    doses = c(1, 2, 3, NA),
    seed = 1L,
    truth = truth
  )
  target <- c(0.2, 0.35)
  result <- summary(sims, target = target)
  classification <- report_mtd_classification(sims, target)
  expect_equal(result@true_mtd, c(1, 2))
  expect_equal(result@prop_at_target, 0.5)
  expect_equal(
    classification$percent[classification$classification == "correct"],
    50
  )
})

test_that("combination target success includes boundaries and excludes missing recommendations", {
  sims <- .DefaultComboSimulations()
  sims@doses[1L, ] <- NA_real_
  truth <- function(dose) 0.35
  expected <- (nrow(sims@doses) - 1L) / nrow(sims@doses)
  expect_equal(
    summary(sims, truth, target = c(0.35, 0.5))@prop_at_target,
    expected
  )
  expect_equal(
    summary(sims, truth, target = c(0.2, 0.35))@prop_at_target,
    expected
  )
  expect_equal(summary(sims, truth, target = 0.35)@prop_at_target, expected)
})
