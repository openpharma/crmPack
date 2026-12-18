# for nextBest methods ----

## some specific helpers ----

### h_info_theory_dist ----

test_that("h_info_theory_dist works as expected for scalars", {
  result <- h_info_theory_dist(0.2, 0.4, 1.2)
  expected <- 0.3298
  expect_equal(result, expected, tolerance = 0.001)
})

test_that("h_info_theory_dist works as expected for vectors", {
  result <- h_info_theory_dist(c(0.5, 0.2), 0.4, 1.2)
  expected <- c(0.04, 0.3298)
  expect_equal(result, expected, tolerance = 0.001)
})

test_that("h_info_theory_dist works as expected for matrices", {
  prob <- matrix(c(0.5, 0.3, 0.7, 0.2), nrow = 2)
  result <- h_info_theory_dist(prob, 0.4, 1.2)
  expected <- matrix(c(0.04, 0.3617, 0.0564, 0.3298), nrow = 2, byrow = TRUE)
  expect_equal(result, expected, tolerance = 0.001)
})

test_that("h_info_theory_dist throws the error for non-conformable args", {
  expect_error(
    h_info_theory_dist(0.2, c(0.4, 0.5), 1.2),
    "Assertion on 'target' failed: Must have length 1."
  )
  expect_error(
    h_info_theory_dist(0.2, 0.4, c(1.2, 1.6)),
    "Assertion on 'asymmetry' failed: Must have length 1."
  )
})

test_that("h_info_theory_dist throws the error for wrong asymmetry", {
  expect_error(
    h_info_theory_dist(0.2, 0.4, 4),
    "Assertion on 'asymmetry' failed: Element 1 is not <= 2."
  )
})

### h_next_best_mg_ci ----

test_that("h_next_best_mg_ci works as expected", {
  model_dlt <- h_get_logistic_indep_beta()
  model_eff <- h_get_eff_log_log(const = 5)

  result <- h_next_best_mg_ci(42.7, 84, 0.3, FALSE, model_dlt, model_eff)
  expected <- list(
    ci_dose_target = c(11.071039, 164.690056),
    ci_ratio_dose_target = 14.8757545,
    ci_dose_mg = c(23.127108, 305.096515),
    ci_ratio_dose_mg = 13.1921604
  )
  expect_equal(result, expected)
})

test_that("h_next_best_mg_ci works as expected (with placebo)", {
  model_dlt <- h_get_logistic_indep_beta()
  model_eff <- h_get_eff_log_log(const = 5)

  result <- h_next_best_mg_ci(42.7, 84, 0.3, TRUE, model_dlt, model_eff)
  expected <- list(
    ci_dose_target = c(11.071039, 164.690056),
    ci_ratio_dose_target = 14.8757545,
    ci_dose_mg = c(26.97598, 293.63161),
    ci_ratio_dose_mg = 10.88493
  )
  expect_equal(result, expected, tolerance = 1e-6)
})

## next best at grid ----

### h_next_best_mg_doses_at_grid ----

test_that("h_next_best_mg_doses_at_grid works as expected", {
  result <- h_next_best_mg_doses_at_grid(
    52.3,
    42.7,
    84,
    seq(25, 200, 25),
    100,
    FALSE
  )
  expected <- list(
    next_dose = 50,
    next_dose_drt = 50,
    next_dose_eot = 25,
    next_dose_mg = 75
  )
  expect_equal(result, expected)
})

test_that("h_next_best_mg_doses_at_grid works as expected (small doselimit)", {
  result <- h_next_best_mg_doses_at_grid(
    52.3,
    42.7,
    84,
    seq(25, 200, 25),
    49,
    FALSE
  )
  expected <- list(
    next_dose = 25,
    next_dose_drt = 25,
    next_dose_eot = 25,
    next_dose_mg = 25
  )
  expect_equal(result, expected)
})

test_that("h_next_best_mg_doses_at_grid works as expected (small doselimit, placebo)", {
  result <- h_next_best_mg_doses_at_grid(
    24,
    42.7,
    84,
    c(0.001, seq(25, 200, 25)),
    49,
    TRUE
  )
  expected <- list(
    next_dose = NA_real_,
    next_dose_drt = NA_real_,
    next_dose_eot = 25,
    next_dose_mg = 25
  )
  expect_equal(result, expected)
})

test_that("h_next_best_mg_doses_at_grid works as expected (td > mg)", {
  result <- h_next_best_mg_doses_at_grid(
    94,
    42.7,
    84,
    seq(25, 200, 25),
    100,
    FALSE
  )
  expected <- list(
    next_dose = 75,
    next_dose_drt = 75,
    next_dose_eot = 25,
    next_dose_mg = 75
  )
  expect_equal(result, expected)
})

## eligible doses ----

### h_next_best_eligible_doses ----

test_that("h_next_best_eligible_doses works as expected", {
  dose_grid <- c(0.001, seq(25, 200, 25))

  # doses
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 79, TRUE),
    dose_grid[2:4]
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 250, TRUE),
    dose_grid[-1]
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 200, TRUE),
    dose_grid[-1]
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 75, TRUE),
    dose_grid[2:4]
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 0.001, TRUE),
    dose_grid[1]
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 0.00001, TRUE),
    numeric(0)
  )

  # levels
  ftttf <- c(FALSE, rep(TRUE, 3), rep(FALSE, 5))
  ft <- c(FALSE, rep(TRUE, 8))
  expect_identical(h_next_best_eligible_doses(dose_grid, 79, TRUE, TRUE), ftttf)
  expect_identical(h_next_best_eligible_doses(dose_grid, 250, TRUE, TRUE), ft)
  expect_identical(h_next_best_eligible_doses(dose_grid, 200, TRUE, TRUE), ft)
  expect_identical(h_next_best_eligible_doses(dose_grid, 75, TRUE, TRUE), ftttf)
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 0.001, TRUE, TRUE),
    !ft
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 0.00001, TRUE, TRUE),
    rep(FALSE, 9)
  )
})

test_that("h_next_best_eligible_doses works as expected (no placebo)", {
  dose_grid <- seq(25, 200, 25)

  # doses
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 79, FALSE),
    dose_grid[1:3]
  )
  expect_identical(h_next_best_eligible_doses(dose_grid, 250, FALSE), dose_grid)
  expect_identical(h_next_best_eligible_doses(dose_grid, 200, FALSE), dose_grid)
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 75, FALSE),
    dose_grid[1:3]
  )
  expect_identical(h_next_best_eligible_doses(dose_grid, 1, FALSE), numeric(0))

  # levels
  tttf <- c(rep(TRUE, 3), rep(FALSE, 5))
  all_true <- rep(TRUE, 8)
  expect_identical(h_next_best_eligible_doses(dose_grid, 79, FALSE, TRUE), tttf)
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 250, FALSE, TRUE),
    all_true
  )
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 200, FALSE, TRUE),
    all_true
  )
  expect_identical(h_next_best_eligible_doses(dose_grid, 75, FALSE, TRUE), tttf)
  expect_identical(
    h_next_best_eligible_doses(dose_grid, 1, FALSE, TRUE),
    !all_true
  )
})

test_that("h_next_best_eligible_doses throws the error for empty dose grid or not sorted", {
  expect_error(
    h_next_best_eligible_doses(numeric(0), 80, FALSE),
    "Assertion on 'dose_grid' failed: Must have length >= 1, but has length 0."
  )
  expect_error(
    h_next_best_eligible_doses(c(2, 1), 80, FALSE),
    "Assertion on 'dose_grid' failed: Must be sorted."
  )
})

## plot ----

### h_next_best_probability_plot ----

test_that("h_next_best_probability_plot supports lollipop and legacy bars", {
  dose_grid <- c(0.0005, 0.01, 0.1, 0.6, 10)
  probability <- c(0.05, 0.1, 0.2, 0.4, 0.8)

  lollipop <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red"
  )
  bars <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red",
    prob_plot_type = "bar"
  )
  log_lollipop <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red",
    dose_scale = "log"
  )
  log_bars <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red",
    prob_plot_type = "bar",
    dose_scale = "log"
  )
  regular_ticks <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red",
    axis_ticks = "regular"
  )
  angled_ticks <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red",
    axis_ticks = "regular",
    axis_text_angle = 30
  )
  factor_lollipop <- h_next_best_probability_plot(
    dose_grid,
    probability,
    "Probability [%]",
    "red",
    dose_scale = "factor"
  )

  expect_s3_class(lollipop$layers[[1L]]$geom, "GeomSegment")
  expect_s3_class(lollipop$layers[[2L]]$geom, "GeomPoint")
  expect_equal(lollipop$layers[[1L]]$aes_params$linewidth, 1.1)
  expect_equal(lollipop$layers[[2L]]$aes_params$size, 2.2)
  expect_s3_class(bars$layers[[1L]]$geom, "GeomBar")
  expect_equal(lollipop$scales$get_scales("x")$breaks, dose_grid)
  expect_equal(
    lollipop$scales$get_scales("x")$labels(c(0.0005, 0.6)),
    c("0.0005", "0.6")
  )
  expect_equal(lollipop$theme$axis.text.x$angle, 45)
  expect_match(log_lollipop$scales$get_scales("x")$trans$name, "^log")
  expect_equal(log_lollipop$scales$get_scales("x")$breaks, dose_grid)
  expect_s3_class(log_bars$layers[[1L]]$geom, "GeomRect")
  expect_equal(nrow(ggplot_build(log_bars)$data[[1L]]), length(dose_grid))
  expect_null(regular_ticks$scales$get_scales("x"))
  expect_equal(regular_ticks$theme$axis.text.x$angle, 0)
  expect_equal(angled_ticks$theme$axis.text.x$angle, 30)
  expect_equal(
    factor_lollipop$scales$get_scales("x")$breaks,
    seq_along(dose_grid)
  )
  expect_equal(
    ggplot_build(factor_lollipop)$data[[2L]]$x,
    seq_along(dose_grid)
  )
  full_probability <- h_next_best_probability_plot(
    dose_grid = 1,
    probability = 1,
    description = "Probability [%]",
    colour = "red",
    prob_plot_type = "bar"
  )
  full_probability <- h_next_best_marker(
    full_probability,
    dose = 1,
    y = 110,
    dose_grid = 1,
    dose_scale = "linear"
  )
  expect_equal(full_probability$coordinates$limits$y, c(0, 115))
  expect_equal(ggplot_build(full_probability)$data[[2L]]$y, 110)
  expect_error(
    h_next_best_probability_plot(
      dose_grid,
      probability,
      "Probability [%]",
      "red",
      prob_plot_type = "invalid"
    ),
    "should be one of"
  )
  expect_error(
    h_next_best_probability_plot(
      dose_grid,
      probability,
      "Probability [%]",
      "red",
      axis_text_angle = Inf
    ),
    "Must be finite"
  )
  expect_error(
    h_next_best_probability_plot(
      dose_grid,
      probability,
      "Probability [%]",
      "red",
      axis_ticks = "invalid"
    ),
    "should be one of"
  )
  expect_error(
    h_next_best_probability_plot(
      dose_grid,
      probability,
      "Probability [%]",
      "red",
      dose_scale = "invalid"
    ),
    "should be one of"
  )
  expect_error(
    h_next_best_probability_plot(
      c(0, dose_grid),
      c(0, probability),
      "Probability [%]",
      "red",
      dose_scale = "log"
    ),
    "requires all doses to be strictly positive"
  )
})

test_that("h_next_best_reference_lines uses the requested line types", {
  plot <- h_next_best_reference_lines(
    ggplot(),
    dose_grid = c(1, 2),
    dose_scale = "linear",
    doselimit = 1,
    safe_dose = 2,
    overdose_threshold = 25
  )
  expect_equal(
    vapply(ggplot_build(plot)$data, `[[`, character(1L), "linetype"),
    c("dashed", "dotted", "dashed")
  )
})

### h_next_best_ncrm_loss_plot ----

test_that("h_next_best_ncrm_loss_plot works as expected", {
  prob_mat <- matrix(
    c(
      0.084,
      0.024,
      0.156,
      0.172,
      0.024,
      1,
      0.284,
      0.122,
      0.348,
      0.336,
      0.138,
      0.22,
      0.632,
      0.854,
      0.496,
      0.492,
      0.838,
      0.42
    ),
    byrow = FALSE,
    ncol = 3,
    dimnames = list(NULL, c("underdosing", "target", "overdose"))
  )
  posterior_loss <- c(0.856, 1.182, 0.746, 0.738, 1.152, 1)

  result <- h_next_best_ncrm_loss_plot(
    prob_mat,
    posterior_loss,
    0.9,
    seq(10, by = 5, length.out = 6),
    5,
    20,
    15,
    FALSE,
    prob_plot_type = "bar"
  )

  overdose_layers <- result$plots_single$plot1$layers
  expect_identical(
    unname(vapply(
      overdose_layers,
      function(x) class(x$geom)[1L],
      character(1L)
    )),
    c("GeomHline", "GeomVline", "GeomBar")
  )

  target_layers <- result$plots_single$plot2$layers
  expect_identical(
    unname(vapply(target_layers, function(x) class(x$geom)[1L], character(1L))),
    c("GeomVline", "GeomVline", "GeomBar")
  )

  loss_layers <- result$plots_single$plot_loss$layers
  expect_identical(loss_layers[[2L]]$aes_params$colour, "blue")
  expect_identical(loss_layers[[2L]]$aes_params$fill, "blue")
  loss_plot_data <- ggplot_build(result$plots_single$plot_loss)$data
  expect_equal(loss_plot_data[[2L]]$y - max(loss_plot_data[[1L]]$y), 0.3)

  expect_doppel("h_next_best_ncrm_loss_plot", result$plot_joint)
  expect_doppel("h_next_best_ncrm_loss_plot_p1", result$plots_single$plot1)
  expect_doppel("h_next_best_ncrm_loss_plot_p2", result$plots_single$plot2)
  expect_doppel(
    "h_next_best_ncrm_loss_plot_p2_ploss",
    result$plots_single$plot_loss
  )
})

test_that("h_next_best_ncrm_loss_plot works as expected (unacceptable specified)", {
  prob_mat <- matrix(
    c(
      0.61,
      0.084,
      0.024,
      0.982,
      0.244,
      0.024,
      0.326,
      0.284,
      0.138,
      0.016,
      0.338,
      0.154,
      0.058,
      0.492,
      0.548,
      0.002,
      0.378,
      0.544,
      0.006,
      0.14,
      0.29,
      0.17,
      0.04,
      0.278
    ),
    byrow = FALSE,
    ncol = 4,
    dimnames = list(
      NULL,
      c("underdosing", "target", "excessive", "unacceptable")
    )
  )
  posterior_loss <- c(0.68, 0.856, 1.152, 0.984, 0.702, 1.124)

  result <- h_next_best_ncrm_loss_plot(
    prob_mat,
    posterior_loss,
    0.9,
    seq(10, by = 5, length.out = 6),
    5,
    20,
    15,
    TRUE,
    prob_plot_type = "bar"
  )
  expect_doppel("h_next_best_ncrm_loss_plot_unacpt", result$plot_joint)
  expect_doppel(
    "h_next_best_ncrm_loss_plot_unacpt_p1",
    result$plots_single$plot1
  )
  expect_doppel(
    "h_next_best_ncrm_loss_plot_unacpt_p2",
    result$plots_single$plot2
  )
  expect_doppel(
    "h_next_best_ncrm_loss_plot_unacpt_p2_ploss",
    result$plots_single$plot_loss
  )
})

test_that("h_next_best_ncrm_loss_plot works as expected (no doselimit)", {
  prob_mat <- matrix(
    c(
      0.084,
      0.024,
      0.156,
      0.172,
      0.024,
      1,
      0.284,
      0.122,
      0.348,
      0.336,
      0.138,
      0.22,
      0.632,
      0.854,
      0.496,
      0.492,
      0.838,
      0.42
    ),
    byrow = FALSE,
    ncol = 3,
    dimnames = list(NULL, c("underdosing", "target", "overdose"))
  )
  posterior_loss <- c(0.856, 1.182, 0.746, 0.738, 1.152, 1)

  result <- h_next_best_ncrm_loss_plot(
    prob_mat,
    posterior_loss,
    0.9,
    seq(10, by = 5, length.out = 6),
    5,
    Inf,
    25,
    FALSE,
    prob_plot_type = "bar"
  )
  expect_doppel("h_next_best_ncrm_loss_plot_nodoselim", result$plot_joint)
})

### h_next_best_tdsamples_plot ----

test_that("h_next_best_tdsamples_plot works as expected", {
  result <- h_next_best_tdsamples_plot(
    1:100,
    50:150,
    100,
    120,
    c(25, 300),
    h_next_best_tdsamples(),
    75,
    60
  )
  suppressWarnings({
    expect_doppel("h_next_best_tdsamples_plot", result)
  })
})

test_that("h_next_best_tdsamples_plot works as expected (no doselimit)", {
  result <- h_next_best_tdsamples_plot(
    1:100,
    50:150,
    100,
    120,
    c(25, 300),
    h_next_best_tdsamples(),
    Inf,
    60
  )
  suppressWarnings({
    expect_doppel("h_next_best_tdsamples_plot_nodoselim", result)
  })
})

### h_next_best_td_plot ----

test_that("h_next_best_td_plot works as expected", {
  data <- h_get_data(empty = TRUE, placebo = FALSE)
  prob_dlt <- c(
    0.11,
    0.22,
    0.31,
    0.37,
    0.43,
    0.47,
    0.5,
    0.53,
    0.55,
    0.57,
    0.59,
    0.6
  )
  result <- h_next_best_td_plot(0.33, 80, 0.27, 70, data, prob_dlt, 200, 75)
  expect_doppel("h_next_best_td_plot", result)
})

test_that("h_next_best_td_plot works as expected (no doselimit)", {
  data <- h_get_data(empty = TRUE, placebo = FALSE)
  prob_dlt <- c(
    0.11,
    0.22,
    0.31,
    0.37,
    0.43,
    0.47,
    0.5,
    0.53,
    0.55,
    0.57,
    0.59,
    0.6
  )
  result <- h_next_best_td_plot(0.33, 80, 0.27, 70, data, prob_dlt, Inf, 75)
  expect_doppel("h_next_best_td_plot_nodoselim", result)
})

### h_next_best_mg_plot ----

test_that("h_next_best_mg_plot works as expected", {
  data <- h_get_data_dual(placebo = FALSE)
  model_dlt <- h_get_logistic_indep_beta()
  model_eff <- h_get_eff_log_log(const = 0)

  result <- h_next_best_mg_plot(
    0.35,
    52.3,
    0.3,
    42.7,
    79.8,
    0.63,
    50,
    70,
    data,
    model_dlt,
    model_eff
  )
  expect_doppel("h_next_best_mg_plot", result)
})

test_that("h_next_best_mg_plot works as expected (no doselimit)", {
  data <- h_get_data_dual(placebo = FALSE)
  model_dlt <- h_get_logistic_indep_beta()
  model_eff <- h_get_eff_log_log(const = 0)

  result <- h_next_best_mg_plot(
    0.35,
    52.3,
    0.3,
    42.7,
    79.8,
    0.63,
    50,
    Inf,
    data,
    model_dlt,
    model_eff
  )
  expect_doppel("h_next_best_mg_plot_nodoselim", result)
})

### h_next_best_mgsamples_plot ----

test_that("h_next_best_mgsamples_plot works as expected", {
  result <- h_next_best_mgsamples_plot(
    0.45,
    104,
    0.4,
    83,
    200,
    c(100, 300, 250, 125, 100, 175, 50, 300, 300, 150),
    75,
    80,
    c(50, 320)
  )
  expect_doppel("h_next_best_mgsamples_plot", result)
})

test_that("h_next_best_mgsamples_plot works as expected (no doselimit)", {
  result <- h_next_best_mgsamples_plot(
    0.35,
    67.5,
    0.3,
    53,
    125,
    c(300, 225, 50, 175, 75, 125, 25, 125, 125, 250),
    50,
    Inf,
    c(25, 300)
  )
  expect_doppel("h_next_best_mgsamples_plot_nodoselim", result)
})

test_that("h_dose_combo_below_limit works as expected", {
  dose_matrix <- cbind(
    c(10, 30, 50, 10, 30, 50, 10, 30, 50, 10, 30, 50),
    c(5, 5, 5, 10, 10, 10, 25, 25, 25, 70, 70, 70)
  )
  dose_limit <- cbind(
    c(10, 20, 30, 40, 50),
    c(NA, 5, 30, NA, Inf)
  )
  result <- h_dose_combo_below_limit(dose_matrix, dose_limit)
  expected <- c(
    FALSE,
    TRUE,
    TRUE,
    FALSE,
    TRUE,
    TRUE,
    FALSE,
    TRUE,
    TRUE,
    FALSE,
    FALSE,
    TRUE
  )
  expect_equal(result, expected)
})
