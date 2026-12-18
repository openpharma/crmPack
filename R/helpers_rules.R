# for nextBest methods ----

## some specific helpers ----

#' Calculating the Information Theoretic Distance
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function which provides the value of the
#' divergence as given by equation in (7) in the reference at
#' https://doi.org/10.1002/sim.8450.
#'
#' @param prob (`numeric`)\cr vector or matrix with probabilities of a DLT occurring.
#' @param target (`number `)\cr single target probability of a DLT.
#' @param asymmetry (`number`)\cr describes the rate of penalization
#'   for overly toxic does, range 0 to 2.
#'
#' @export
#' @examples
#' h_info_theory_dist(c(0.5, 0.2), 0.4, 1.2)
h_info_theory_dist <- function(prob, target, asymmetry) {
  assert_probabilities(prob)
  assert_true(test_vector(prob) || test_matrix(prob))
  assert_number(target, finite = TRUE)
  assert_number(asymmetry, lower = 0, upper = 2)

  ((prob - target)^2) / (((prob^asymmetry) * (1 - prob)^(2 - asymmetry)))
}

#' Credibility Intervals for Max Gain and Target Doses at `nextBest-NextBestMaxGain` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function for [`nextBest-NextBestMaxGain()`] method. It computes a
#' 95% credibility intervals for given target dose and max gain dose.
#' It also returns a ratio of upper and lower bounds of the interval.
#'
#' @param dose_target (`number`)\cr target dose estimate.
#' @param dose_mg (`number`)\cr the dose corresponding to the maximum gain.
#' @param prob_target (`proportion`)\cr target DLT probability.
#' @param placebo (`flag`)\cr if `TRUE` the first dose level in the dose grid used
#'   is considered as placebo. This is needed to adjust the max gain dose using
#'   efficacy constant value. If the `placebo` was used, then the `model_eff@const`
#'   is added to `dose_mg`.
#' @param model (`ModelTox`)\cr the DLT model.
#' @param model_eff (`Effloglog`)\cr the efficacy model.
#'
#' @references
#'   \insertRef{YeungWhiteheadReignerBeyerDiackJaki2015}{crmPack}
#'
#' @export
#'
h_next_best_mg_ci <- function(
  dose_target,
  dose_mg,
  prob_target,
  placebo,
  model,
  model_eff
) {
  assert_number(dose_target, na.ok = TRUE)
  assert_number(dose_mg, na.ok = TRUE)
  assert_probability(prob_target)
  assert_flag(placebo)
  assert_class(model, "ModelTox")
  assert_class(model_eff, "Effloglog")

  # Find the variance of the log of target dose.
  mat <- matrix(
    c(
      -1 / (model@phi2),
      -(log(prob_target / (1 - prob_target)) - model@phi1) / (model@phi2)^2
    ),
    nrow = 1
  )
  var_dose_target <- as.vector(mat %*% model@Pcov %*% t(mat))

  # 95% credibility interval for target dose.
  ci_dose_target <- exp(
    log(dose_target) + c(-1, 1) * 1.96 * sqrt(var_dose_target)
  )
  cir_dose_target <- ci_dose_target[2] / ci_dose_target[1]

  # Find the variance of the log of dose_mg.
  # First, find the covariance matrix of all the parameters, phi1, phi2, theta1 and theta2
  # given that phi1 and phi2 are independent of theta1 and theta2.
  log_dose_mg <- log(dose_mg + ifelse(placebo, model_eff@const, 0))

  # Find a delta_g matrix for a variance according to Yeung et. al (2015).
  mean_eff_mg <- model_eff@theta1 + model_eff@theta2 * log(log_dose_mg)
  denom <- model@phi2 * mean_eff_mg * (1 + model@phi2 * log_dose_mg)
  dgphi1 <- -(mean_eff_mg * log_dose_mg * model@phi2 - model_eff@theta2) / denom
  dgphi2 <- -(log_dose_mg *
    (mean_eff_mg * (1 + log_dose_mg * model@phi2) - model_eff@theta2)) /
    denom
  dgtheta1 <- -(log_dose_mg * model@phi2) / denom
  dgtheta2_num <- -(exp(model@phi1 + model@phi2 * log_dose_mg) *
    (model@phi2 * log_dose_mg * log(log_dose_mg) - 1) -
    1)
  dgtheta2 <- dgtheta2_num / denom
  delta_g <- matrix(c(dgphi1, dgphi2, dgtheta1, dgtheta2), 4, 1)

  zero_matrix <- matrix(0, 2, 2)
  cov_beta <- cbind(
    rbind(model@Pcov, zero_matrix),
    rbind(zero_matrix, model_eff@Pcov)
  )
  var_log_dose_mg <- as.vector(t(delta_g) %*% cov_beta %*% delta_g)

  # 95% credibility interval for max gain dose.
  ci_mg <- exp(log_dose_mg + c(-1, 1) * 1.96 * sqrt(var_log_dose_mg))
  ci_ratio_mg <- ci_mg[2] / ci_mg[1]

  list(
    ci_dose_target = ci_dose_target,
    ci_ratio_dose_target = cir_dose_target,
    ci_dose_mg = ci_mg,
    ci_ratio_dose_mg = ci_ratio_mg
  )
}

## next best at grid ----

#' Get Closest Grid Doses for a Given Target Doses for `nextBest-NextBestMaxGain` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function that for a given target doses finds the dose in grid that is
#' closest and below the target. There are four different targets in the context
#' of [`nextBest-NextBestMaxGain()`] method: \eqn{min(`dose_mg`, `dose_target_drt`)},
#' `dose_mg`, `dose_target_drt` or `dose_target_eot`.
#'
#' @param dose_target_drt (`number`)\cr target dose estimate during the trial.
#' @param dose_target_eot (`number`)\cr target dose estimate at the end of the trial.
#' @param dose_mg (`number`)\cr the dose corresponding to the maximum gain.
#' @param dose_grid (`numeric`)\cr all possible doses.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param placebo (`flag`)\cr if `TRUE` the first dose level in the `dose_grid`
#'   is considered as placebo.
#'
#' @export
#'
h_next_best_mg_doses_at_grid <- function(
  dose_target_drt,
  dose_target_eot,
  dose_mg,
  dose_grid,
  doselimit,
  placebo
) {
  assert_number(dose_target_drt, na.ok = TRUE)
  assert_number(dose_target_eot, na.ok = TRUE)
  assert_number(dose_mg, na.ok = TRUE)

  doses_eligible <- h_next_best_eligible_doses(dose_grid, doselimit, placebo)

  # h_find_interval assumes that elements in doses_eligible are strictly increasing.
  next_dose_lev <- h_find_interval(
    min(dose_mg, dose_target_drt),
    doses_eligible
  )
  next_dose <- doses_eligible[next_dose_lev]

  next_dose_mg_lev <- h_find_interval(dose_mg, doses_eligible)
  next_dose_mg <- doses_eligible[next_dose_mg_lev]

  next_dose_lev_drt <- h_find_interval(dose_target_drt, doses_eligible)
  next_dose_drt <- doses_eligible[next_dose_lev_drt]

  next_dose_lev_eot <- h_find_interval(dose_target_eot, doses_eligible)
  next_dose_eot <- doses_eligible[next_dose_lev_eot]

  next_dose_list <- list(
    next_dose = next_dose,
    next_dose_drt = next_dose_drt,
    next_dose_eot = next_dose_eot,
    next_dose_mg = next_dose_mg
  )
}

## eligible doses ----

#' Get Eligible Doses from the Dose Grid.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function that gets the eligible doses from the dose grid.
#' The eligible doses are the doses which do not exceed a given
#' `doselimit`. For placebo design, if safety allows (i.e. if there is at least
#' one non-placebo dose which does not exceed the dose limit), the placebo dose
#' is then excluded from the eligible doses.
#'
#' @param dose_grid (`numeric`)\cr all possible doses.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param placebo (`flag`)\cr if `TRUE` the first dose level in the `dose_grid`
#'   is considered as placebo.
#' @param levels (`flag`)\cr if `TRUE` the levels of eligible doses are returned,
#'   otherwise, the doses (default).
#'
#' @return A numeric vector with eligible doses or eligible dose levels if `levels`
#'   flag is `TRUE`.
#'
#' @export
#' @examples
#' dose_grid <- c(0.001, seq(25, 200, 25))
#' h_next_best_eligible_doses(dose_grid, 79, TRUE)
#' h_next_best_eligible_doses(dose_grid, 24, TRUE)
h_next_best_eligible_doses <- function(
  dose_grid,
  doselimit,
  placebo,
  levels = FALSE
) {
  assert_numeric(
    dose_grid,
    finite = TRUE,
    any.missing = FALSE,
    min.len = 1L,
    sorted = TRUE
  )
  assert_number(doselimit)
  assert_flag(placebo)
  assert_flag(levels)

  is_dose_eligible <- dose_grid <= doselimit
  if (placebo && sum(is_dose_eligible) > 1L) {
    is_dose_eligible[1] <- FALSE
  }

  if (levels) {
    is_dose_eligible
  } else {
    dose_grid[is_dose_eligible]
  }
}

## plot ----

#' Format Dose-Axis Labels
#'
#' Formats dose values without scientific notation or trailing zeroes so the
#' same labels can be used across dose-related plots.
#'
#' @param x (`numeric`)\cr dose values.
#'
#' @return A character vector of formatted dose labels.
#'
#' @keywords internal
h_dose_axis_labels <- function(x) {
  format(
    x,
    scientific = FALSE,
    trim = TRUE,
    drop0trailing = TRUE
  )
}

#' Convert Dose Values to Plot Positions
#'
#' @param dose (`numeric`) dose values to position.
#' @param dose_grid (`numeric`) ordered dose grid.
#' @param dose_scale (`string`) dose-axis scale.
#'
#' @return Numeric plot positions. For a factor scale these are equally spaced
#'   dose-level indices; otherwise the original dose values are returned.
#'
#' @keywords internal
h_dose_plot_position <- function(dose, dose_grid, dose_scale) {
  if (!identical(dose_scale, "factor")) {
    return(dose)
  }
  if (length(dose_grid) == 1L) {
    return(rep(1, length(dose)))
  }
  stats::approx(
    x = dose_grid,
    y = seq_along(dose_grid),
    xout = dose,
    rule = 2
  )$y
}

#' Add Next-Best Dose References to a Probability Plot
#'
#' @param plot (`ggplot`) plot to decorate.
#' @param dose_grid (`numeric`) ordered dose grid.
#' @param dose_scale (`string`) dose-axis scale.
#' @param doselimit (`number`) maximum allowed next dose.
#' @param safe_dose (`number`) maximum dose passing the overdose criterion.
#' @param overdose_threshold (`number`) overdose probability threshold in
#'   percentage points.
#'
#' @return The decorated `ggplot2` object.
#'
#' @keywords internal
h_next_best_reference_lines <- function(
  plot,
  dose_grid,
  dose_scale,
  doselimit = NA_real_,
  safe_dose = NA_real_,
  overdose_threshold = NA_real_
) {
  has_reference <-
    is.finite(doselimit) ||
    is.finite(safe_dose) ||
    is.finite(overdose_threshold)
  if (is.finite(overdose_threshold)) {
    plot <- plot +
      geom_hline(
        data = data.frame(y = overdose_threshold),
        aes(
          yintercept = .data$y,
          colour = "Overdose Threshold",
          linetype = "Overdose Threshold"
        ),
        linewidth = 1.1
      )
  }
  if (is.finite(doselimit)) {
    plot <- plot +
      geom_vline(
        data = data.frame(
          x = h_dose_plot_position(doselimit, dose_grid, dose_scale)
        ),
        aes(
          xintercept = .data$x,
          colour = "Increment Rule",
          linetype = "Increment Rule"
        ),
        linewidth = 1.1
      )
  }
  if (is.finite(safe_dose)) {
    plot <- plot +
      geom_vline(
        data = data.frame(
          x = h_dose_plot_position(safe_dose, dose_grid, dose_scale)
        ),
        aes(
          xintercept = .data$x,
          colour = "Safety Rule",
          linetype = "Safety Rule"
        ),
        linewidth = 1.1
      )
  }
  if (!has_reference) {
    return(plot)
  }
  plot +
    scale_colour_manual(
      name = NULL,
      values = c(
        "Increment Rule" = "black",
        "Safety Rule" = "red",
        "Overdose Threshold" = "black"
      ),
      guide = guide_legend(order = 1L)
    ) +
    scale_linetype_manual(
      name = NULL,
      values = c(
        "Increment Rule" = "dotted",
        "Safety Rule" = "dashed",
        "Overdose Threshold" = "dashed"
      ),
      guide = guide_legend(order = 1L)
    )
}

#' Add the Next-Best Dose Marker
#'
#' @param plot (`ggplot`) plot to decorate.
#' @param dose (`number`) dose to mark.
#' @param y (`number`) vertical marker position.
#' @param dose_grid (`numeric`) ordered dose grid.
#' @param dose_scale (`string`) dose-axis scale.
#' @param label (`string`) marker label in the legend.
#' @param colour (`string`) marker colour.
#'
#' @return The decorated `ggplot2` object.
#'
#' @keywords internal
h_next_best_marker <- function(
  plot,
  dose,
  y,
  dose_grid,
  dose_scale,
  label = "Dose Recommendation",
  colour = "blue"
) {
  plot +
    geom_point(
      data = data.frame(
        x = h_dose_plot_position(dose, dose_grid, dose_scale),
        y = y
      ),
      aes(
        x = .data$x,
        y = .data$y,
        shape = label
      ),
      size = 3,
      colour = colour,
      fill = colour
    ) +
    scale_shape_manual(
      name = NULL,
      values = stats::setNames(25, label),
      guide = guide_legend(
        order = 2L,
        override.aes = list(colour = colour, fill = colour)
      )
    )
}

#' Arrange Plots with Aligned Panels
#'
#' @description Aligns the widths of all plot-table columns before arranging
#'   plots vertically. This keeps corresponding x-axes aligned when plots have
#'   legends of different widths.
#'
#' @param ... (`ggplot`) plots to arrange.
#' @param nrow (`count`) number of rows in the arrangement.
#'
#' @return A `gtable` object containing the aligned plots.
#'
#' @keywords internal
h_arrange_plots_aligned <- function(..., nrow = length(list(...))) {
  grobs <- lapply(list(...), ggplotGrob)
  aligned_widths <- do.call(
    grid::unit.pmax,
    lapply(grobs, function(x) x$widths)
  )
  grobs <- lapply(grobs, function(x) {
    x$widths <- aligned_widths
    x
  })
  gridExtra::arrangeGrob(grobs = grobs, nrow = nrow)
}

#' Plot a Probability Across a Dose Grid
#'
#' Creates a one-dimensional probability plot using either lollipops or the
#' legacy bars.
#'
#' @param dose_grid (`numeric`)
#'   dose grid.
#' @param probability (`proportion`)
#'   probability at each dose-grid value.
#' @param description (`string`)
#'   y-axis label.
#' @param colour (`string`)
#'   colour used for the probability geometry.
#' @param prob_plot_type (`string`)
#'   probability geometry, either `"lollipop"` or `"bar"`.
#' @param dose_scale (`string`)
#'   dose-axis scale: `"linear"`, `"log"`, or `"factor"` for equally spaced
#'   dose levels. The log scale requires all doses to be strictly positive.
#' @param axis_ticks (`string`)
#'   x-axis tick positions, either at each dose-grid value (`"dosegrid"`, the
#'   default) or at regular positions selected by `ggplot2` (`"regular"`).
#' @param axis_text_angle (`number`)
#'   rotation angle for x-axis tick labels. Defaults to 45 degrees for
#'   `axis_ticks = "dosegrid"` and 0 degrees for `axis_ticks = "regular"`.
#' @param base_plot (`ggplot`)
#'   plot containing any background layers to draw below the probability
#'   geometry.
#' @param fixed_y_axis (`flag`)
#'   whether to use the standard probability y-axis extending to 115 percent.
#'   If `FALSE`, the upper y-axis limit and breaks are determined from the data.
#'
#' @return A `ggplot2` object.
#'
#' @keywords internal
h_next_best_probability_plot <- function(
  dose_grid,
  probability,
  description,
  colour,
  prob_plot_type = c("lollipop", "bar"),
  dose_scale = c("linear", "log", "factor"),
  axis_ticks = c("dosegrid", "regular"),
  axis_text_angle = ifelse(match.arg(axis_ticks) == "dosegrid", 45, 0),
  base_plot = ggplot(),
  fixed_y_axis = TRUE
) {
  assert_numeric(dose_grid, finite = TRUE, any.missing = FALSE, sorted = TRUE)
  assert_probabilities(probability)
  assert_true(length(dose_grid) == length(probability))
  assert_string(description)
  assert_string(colour)
  prob_plot_type <- match.arg(prob_plot_type)
  dose_scale <- match.arg(dose_scale)
  axis_ticks <- match.arg(axis_ticks)
  assert_number(axis_text_angle, finite = TRUE)
  assert_class(base_plot, "ggplot")
  assert_flag(fixed_y_axis)
  if (identical(dose_scale, "log") && any(dose_grid <= 0)) {
    stop(
      "`dose_scale = \"log\"` requires all doses to be strictly positive.",
      call. = FALSE
    )
  }

  plot_data <- data.frame(
    Dose = h_dose_plot_position(dose_grid, dose_grid, dose_scale),
    y = probability * 100
  )
  plot <- base_plot

  plot <- if (identical(prob_plot_type, "lollipop")) {
    plot +
      geom_segment(
        data = plot_data,
        aes(x = .data$Dose, xend = .data$Dose, y = 0, yend = .data$y),
        linewidth = 1.1,
        lineend = "round",
        colour = colour
      ) +
      geom_point(
        data = plot_data,
        aes(x = .data$Dose, y = .data$y),
        size = 2.2,
        colour = colour
      )
  } else if (!identical(dose_scale, "log")) {
    bar_width <- if (length(dose_grid) > 1L) {
      min(diff(plot_data$Dose)) / 2
    } else {
      1
    }
    plot +
      geom_bar(
        data = plot_data,
        aes(x = .data$Dose, y = .data$y),
        stat = "identity",
        position = "identity",
        width = bar_width,
        colour = colour,
        fill = colour
      )
  } else {
    # On a log scale, define bar boundaries in transformed space so bars remain
    # visible and evenly sized across an uneven dose grid.
    log_dose <- log10(dose_grid)
    half_width <- if (length(dose_grid) > 1L) {
      min(diff(log_dose)) / 4
    } else {
      0.25
    }
    plot_data$xmin <- 10^(log_dose - half_width)
    plot_data$xmax <- 10^(log_dose + half_width)
    plot +
      geom_rect(
        data = plot_data,
        aes(
          xmin = .data$xmin,
          xmax = .data$xmax,
          ymin = 0,
          ymax = .data$y
        ),
        colour = colour,
        fill = colour
      )
  }

  plot <- plot + ylab(description)
  plot <- if (fixed_y_axis) {
    plot +
      scale_y_continuous(breaks = seq(0, 100, 25)) +
      coord_cartesian(ylim = c(0, 115))
  } else {
    plot + scale_y_continuous(expand = expansion(mult = c(0, 0.05)))
  }
  plot <- plot +
    theme(
      axis.text.x = element_text(
        angle = axis_text_angle,
        hjust = ifelse(axis_text_angle == 0, 0.5, 1)
      )
    )
  if (identical(dose_scale, "factor") || identical(axis_ticks, "dosegrid")) {
    plot <- plot + theme(panel.grid.minor = element_blank())
  }
  if (identical(dose_scale, "log")) {
    if (identical(axis_ticks, "dosegrid")) {
      plot + scale_x_log10(breaks = dose_grid, labels = h_dose_axis_labels)
    } else {
      plot + scale_x_log10()
    }
  } else if (identical(dose_scale, "factor")) {
    plot +
      scale_x_continuous(
        breaks = seq_along(dose_grid),
        labels = h_dose_axis_labels(dose_grid)
      )
  } else if (identical(axis_ticks, "dosegrid")) {
    plot +
      scale_x_continuous(
        breaks = dose_grid,
        labels = h_dose_axis_labels
      )
  } else {
    plot
  }
}

#' Add the Safety-Rule Dose Marker
#'
#' @param plot (`ggplot`) plot to decorate.
#' @param safe_dose (`number`) maximum dose passing the overdose criterion.
#' @param probability (`proportion`) probability at each dose-grid value.
#' @param dose_grid (`numeric`) ordered dose grid.
#' @param dose_scale (`string`) dose-axis scale.
#'
#' @return The decorated `ggplot2` object, or the original plot when there is
#'   no finite safe dose.
#'
#' @keywords internal
h_next_best_safety_marker <- function(
  plot,
  safe_dose,
  probability,
  dose_grid,
  dose_scale
) {
  if (!is.finite(safe_dose)) {
    return(plot)
  }
  safe_dose_level <- match(safe_dose, dose_grid)
  h_next_best_marker(
    plot,
    safe_dose,
    probability[safe_dose_level] * 100 + 10,
    dose_grid,
    dose_scale,
    label = "Safety Rule",
    colour = "red"
  )
}

#' Building the Plot for `nextBest-NextBestNCRMLoss` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function which creates the plot for [`nextBest-NextBestNCRMLoss()`]
#' method.
#'
#' @param prob_mat (`numeric`)\cr matrix with probabilities of a grid doses
#'   to be in a given interval. If `is_unacceptable_specified` is `TRUE`, there
#'   must be 4 intervals (columns) in `prob_mat`: `underdosing`, `target`,
#'   `excessive`, `unacceptable`. Otherwise, there must be 3 intervals (columns):
#'   `underdosing`, `target`, `overdose`. Number of rows must be equal to number
#'   of doses in a grid.
#' @param posterior_loss (`numeric`)\cr posterior losses.
#' @param max_overdose_prob (`number`)\cr maximum overdose posterior
#'   probability that is allowed.
#' @param dose_grid (`numeric`)\cr dose grid.
#' @param max_eligible_dose_level (`number`)\cr maximum eligible dose level in
#'   the `dose_grid`.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param next_dose (`number`)\cr next best dose.
#' @param is_unacceptable_specified (`flag`)\cr is unacceptable interval specified?
#' @param prob_plot_type (`string`)\cr probability geometry, either
#'   `"lollipop"` or `"bar"`.
#' @param dose_scale (`string`)\cr dose-axis scale: `"linear"`, `"log"`, or
#'   `"factor"` for equally spaced dose levels. The log scale requires all
#'   doses to be strictly positive.
#' @param axis_ticks (`string`)\cr x-axis tick positions, either at each
#'   dose-grid value (`"dosegrid"`, the default) or at regular positions
#'   selected by `ggplot2` (`"regular"`).
#' @param axis_text_angle (`number`)\cr rotation angle for x-axis tick labels.
#'   Defaults to 45 degrees for `axis_ticks = "dosegrid"` and 0 degrees for
#'   `axis_ticks = "regular"`.
#' @param safe_dose_marker (`string`)\cr mark the maximum dose passing the
#'   overdose criterion with a red dashed `"line"` (default) or a red
#'   `"triangle"` above its probability geometry.
#'
#' @export
h_next_best_ncrm_loss_plot <- function(
  prob_mat,
  posterior_loss,
  max_overdose_prob,
  dose_grid,
  max_eligible_dose_level,
  doselimit,
  next_dose,
  is_unacceptable_specified,
  prob_plot_type = c("lollipop", "bar"),
  dose_scale = c("linear", "log", "factor"),
  axis_ticks = c("dosegrid", "regular"),
  axis_text_angle = ifelse(match.arg(axis_ticks) == "dosegrid", 45, 0),
  safe_dose_marker = c("line", "triangle")
) {
  assert_numeric(dose_grid, finite = TRUE, any.missing = FALSE, sorted = TRUE)
  n_grid <- length(dose_grid)
  assert_flag(is_unacceptable_specified)
  assert_probabilities(prob_mat)
  assert_matrix(
    prob_mat,
    min.cols = 3,
    max.cols = 4,
    nrows = n_grid,
    col.names = "named"
  )
  if (!is_unacceptable_specified) {
    assert_names(
      colnames(prob_mat),
      permutation.of = c("underdosing", "target", "overdose")
    )
  } else {
    assert_names(
      colnames(prob_mat),
      permutation.of = c("underdosing", "target", "excessive", "unacceptable")
    )
  }
  assert_numeric(
    posterior_loss,
    finite = TRUE,
    any.missing = FALSE,
    len = n_grid
  )
  assert_probability(max_overdose_prob)
  assert_number(max_eligible_dose_level, lower = 0, upper = n_grid)
  assert_number(doselimit)
  assert_number(next_dose, na.ok = TRUE)
  prob_plot_type <- match.arg(prob_plot_type)
  dose_scale <- match.arg(dose_scale)
  axis_ticks <- match.arg(axis_ticks)
  safe_dose_marker <- match.arg(safe_dose_marker)
  assert_number(axis_text_angle, finite = TRUE)

  safe_dose <- if (max_eligible_dose_level > 0) {
    dose_grid[max_eligible_dose_level]
  } else {
    NA_real_
  }

  # Build plots, first for the target probability. Reference lines are added
  # before the probability geometry so it remains visible where layers overlap.
  p1 <- h_next_best_reference_lines(
    ggplot(),
    dose_grid,
    dose_scale,
    doselimit,
    safe_dose
  )

  p1 <- h_next_best_probability_plot(
    dose_grid = dose_grid,
    probability = prob_mat[, "target"],
    description = "Target probability [%]",
    colour = "darkgreen",
    prob_plot_type = prob_plot_type,
    dose_scale = dose_scale,
    axis_ticks = axis_ticks,
    axis_text_angle = axis_text_angle,
    base_plot = p1
  )

  loss_plot_data <- data.frame(
    Dose = h_dose_plot_position(dose_grid, dose_grid, dose_scale),
    y = posterior_loss
  )
  p_loss <- ggplot() +
    # For the loss function.
    geom_bar(
      data = loss_plot_data,
      aes(x = .data$Dose, y = .data$y),
      stat = "identity",
      position = "identity",
      width = if (length(dose_grid) > 1L) {
        min(diff(loss_plot_data$Dose)) / 2
      } else {
        1
      },
      colour = "darkgreen",
      fill = "darkgreen"
    ) +
    geom_point(
      aes(
        x = h_dose_plot_position(next_dose, dose_grid, dose_scale),
        y = max(posterior_loss) + 0.3
      ),
      size = 3,
      pch = 25,
      col = "blue",
      bg = "blue"
    ) +
    ylab("Loss function")

  if (identical(dose_scale, "factor")) {
    p_loss <- p_loss +
      scale_x_continuous(
        breaks = seq_along(dose_grid),
        labels = h_dose_axis_labels(dose_grid)
      )
  } else if (identical(dose_scale, "log")) {
    p_loss <- p_loss +
      scale_x_log10(
        breaks = if (identical(axis_ticks, "dosegrid")) dose_grid else waiver(),
        labels = if (identical(axis_ticks, "dosegrid")) {
          h_dose_axis_labels
        } else {
          waiver()
        }
      )
  }

  if (!is_unacceptable_specified) {
    # Second, for the overdosing probability.
    p2 <- h_next_best_reference_lines(
      ggplot(),
      dose_grid,
      dose_scale,
      safe_dose = if (identical(safe_dose_marker, "line")) {
        safe_dose
      } else {
        NA_real_
      },
      overdose_threshold = max_overdose_prob * 100
    )
    p2 <- h_next_best_probability_plot(
      dose_grid = dose_grid,
      probability = prob_mat[, "overdose"],
      description = "Overdose probability [%]",
      colour = "red",
      prob_plot_type = prob_plot_type,
      dose_scale = dose_scale,
      axis_ticks = axis_ticks,
      axis_text_angle = axis_text_angle,
      base_plot = p2
    )
    if (identical(safe_dose_marker, "triangle")) {
      p2 <- h_next_best_safety_marker(
        p2,
        safe_dose,
        prob_mat[, "overdose"],
        dose_grid,
        dose_scale
      )
    }

    # Combine it all together.
    plots_single <- list(plot1 = p2, plot2 = p1, plot_loss = p_loss)
    plot_joint <- h_arrange_plots_aligned(p2, p1, p_loss, nrow = 3)
  } else {
    # Plot in case of 4 toxicity intervals. Second, for the overdosing probability.
    p2 <- h_next_best_probability_plot(
      dose_grid = dose_grid,
      probability = prob_mat[, "excessive"],
      description = "Excessive probability [%]",
      colour = "red",
      prob_plot_type = prob_plot_type,
      dose_scale = dose_scale,
      axis_ticks = axis_ticks,
      axis_text_angle = axis_text_angle,
      base_plot = h_next_best_reference_lines(
        ggplot(),
        dose_grid,
        dose_scale,
        safe_dose = if (identical(safe_dose_marker, "line")) {
          safe_dose
        } else {
          NA_real_
        }
      )
    )
    if (identical(safe_dose_marker, "triangle")) {
      p2 <- h_next_best_safety_marker(
        p2,
        safe_dose,
        prob_mat[, "excessive"],
        dose_grid,
        dose_scale
      )
    }

    p3 <- h_next_best_probability_plot(
      dose_grid = dose_grid,
      probability = prob_mat[, "unacceptable"],
      description = "Unacceptable probability [%]",
      colour = "red",
      prob_plot_type = prob_plot_type,
      dose_scale = dose_scale,
      axis_ticks = axis_ticks,
      axis_text_angle = axis_text_angle,
      base_plot = h_next_best_reference_lines(
        ggplot(),
        dose_grid,
        dose_scale,
        safe_dose = if (identical(safe_dose_marker, "line")) {
          safe_dose
        } else {
          NA_real_
        }
      )
    )
    if (identical(safe_dose_marker, "triangle")) {
      p3 <- h_next_best_safety_marker(
        p3,
        safe_dose,
        prob_mat[, "unacceptable"],
        dose_grid,
        dose_scale
      )
    }

    # Combine it all together.
    plots_single <- list(plot1 = p2, plot2 = p3, plot3 = p1, plot_loss = p_loss)
    plot_joint <- h_arrange_plots_aligned(p2, p3, p1, p_loss, nrow = 4)
  }

  list(plots_single = plots_single, plot_joint = plot_joint)
}

#' Building the Plot for `nextBest-NextBestTDsamples` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function which creates the plot for [`nextBest-NextBestTDsamples()`]
#' method.
#'
#' @param dose_target_drt_samples (`numeric`)\cr vector of in-trial samples.
#' @param dose_target_eot_samples (`numeric`)\cr vector of end-of-trial samples.
#' @param dose_target_drt (`number`)\cr target in-trial estimate.
#' @param dose_target_eot (`number`)\cr target end-of-trial estimate.
#' @param dose_grid_range (`numeric`)\cr range of dose grid.
#' @param nextBest (`NextBestTDsamples`)\cr the rule for the next best dose.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param next_dose (`number`)\cr next best dose.
#'
#' @export
#'
h_next_best_tdsamples_plot <- function(
  dose_target_drt_samples,
  dose_target_eot_samples,
  dose_target_drt,
  dose_target_eot,
  dose_grid_range,
  nextBest,
  doselimit,
  next_dose
) {
  assert_numeric(dose_target_drt_samples, any.missing = FALSE)
  assert_numeric(dose_target_eot_samples, any.missing = FALSE)
  assert_number(dose_target_drt)
  assert_number(dose_target_eot)
  assert_range(dose_grid_range, finite = TRUE, unique = FALSE)
  assert_class(nextBest, "NextBestTDsamples")
  assert_number(doselimit)
  assert_number(next_dose, na.ok = TRUE)

  lbl1 <- paste("TD", nextBest@prob_target_drt * 100, "Estimate")
  lbl2 <- paste("TD", nextBest@prob_target_eot * 100, "Estimate")
  labels <- data.frame(
    Type = c("during", "end", "Max", "Next"),
    Alpha = c(0.25, 0.25, 1, 1),
    x = c(
      dose_target_drt,
      dose_target_eot,
      min(doselimit, dose_grid_range[2]),
      next_dose
    )
  )
  p <- ggplot(
    data = rbind(
      data.frame(period = "during", TD = dose_target_drt_samples),
      data.frame(period = "end", TD = dose_target_eot_samples)
    ),
    aes(x = .data$TD, colour = .data$period),
  ) +
    geom_density(
      aes(fill = .data$period, colour = .data$period),
      alpha = 0.25,
      bounds = dose_grid_range,
      show.legend = FALSE
    ) +
    geom_vline(data = labels, aes(xintercept = x, colour = Type)) +
    ylab("Posterior density") +
    scale_colour_manual(
      name = NULL,
      values = c(
        "during" = "orange",
        "end" = "violet",
        "Max" = "red",
        "Next" = "blue"
      ),
      labels = c("during" = lbl1, "end" = lbl2, "Max" = "Max", "Next" = "Next")
    ) +
    scale_fill_manual(
      values = c("during" = "orange", "end" = "violet")
    )
}

#' Building the Plot for `nextBest-NextBestTD` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function which creates the plot for [`nextBest-NextBestTD()`] method.
#'
#' @param prob_target_drt (`proportion`)\cr target DLT probability during the trial.
#' @param dose_target_drt (`number`)\cr target dose estimate during the trial.
#' @param prob_target_eot (`proportion`)\cr target DLT probability at the end of the trial.
#' @param dose_target_eot (`number`)\cr target dose estimate at the end of the trial.
#' @param data (`Data`)\cr the data object from which the dose grid will be fetched.
#' @param prob_dlt (`numeric`)\cr DLT probabilities for doses in grid.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param next_dose (`number`)\cr next best dose.
#'
#' @export
#'
h_next_best_td_plot <- function(
  prob_target_drt,
  dose_target_drt,
  prob_target_eot,
  dose_target_eot,
  data,
  prob_dlt,
  doselimit,
  next_dose
) {
  assert_probability(prob_target_drt)
  assert_number(dose_target_drt)
  assert_probability(prob_target_eot)
  assert_number(dose_target_eot)
  assert_class(data, "Data")
  assert_probabilities(prob_dlt, len = data@nGrid)
  assert_number(doselimit)
  assert_number(next_dose, na.ok = TRUE)

  dosegrid_range <- dose_grid_range(data)

  p <- ggplot(
    data = data.frame(x = data@doseGrid, y = prob_dlt),
    aes(x = .data$x, y = .data$y)
  ) +
    geom_line(colour = "red", linewidth = 1.5) +
    coord_cartesian(xlim = c(0, dosegrid_range[2])) +
    ylim(c(0, 1)) +
    xlab("Dose Levels") +
    ylab("Probability of DLT")
  if (
    h_in_range(dose_target_drt, range = dosegrid_range, bounds_closed = TRUE)
  ) {
    p <- p +
      geom_point(
        data = data.frame(x = dose_target_drt, y = prob_target_drt),
        aes(x = .data$x, y = .data$y),
        colour = "orange",
        shape = 15,
        size = 8
      ) +
      annotate(
        geom = "text",
        label = paste("TD", prob_target_drt * 100, "Estimate"),
        x = dose_target_drt + 1,
        y = prob_target_drt - 0.2,
        size = 5,
        colour = "orange"
      )
  }

  if (
    h_in_range(dose_target_eot, range = dosegrid_range, bounds_closed = TRUE)
  ) {
    p <- p +
      geom_point(
        data = data.frame(x = dose_target_eot, y = prob_target_eot),
        aes(x = .data$x, y = .data$y),
        colour = "violet",
        shape = 16,
        size = 8
      ) +
      annotate(
        geom = "text",
        label = paste("TD", prob_target_eot * 100, "Estimate"),
        x = dose_target_eot + 1,
        y = prob_target_eot - 0.1,
        size = 5,
        colour = "violet"
      )
  }

  maxdoselimit <- min(doselimit, dosegrid_range[2])

  p +
    geom_vline(xintercept = maxdoselimit, colour = "brown", lwd = 1.1) +
    geom_text(
      data = data.frame(x = maxdoselimit, y = 0),
      aes(x = .data$x, y = .data$y, label = "Max", hjust = +1, vjust = -30),
      angle = 90,
      vjust = 1.5,
      hjust = 0.5,
      colour = "brown",
    ) +
    geom_vline(xintercept = next_dose, colour = "purple", lwd = 1.1) +
    geom_text(
      data = data.frame(x = next_dose, y = 0),
      aes(x = .data$x, y = .data$y, label = "Next", hjust = 0, vjust = -30),
      angle = 90,
      vjust = -0.5,
      hjust = 0.5,
      colour = "purple"
    )
}

#' Building the Plot for `nextBest-NextBestMaxGain` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function which creates the plot for [`nextBest-NextBestMaxGain()`] method.
#'
#' @param prob_target_drt (`proportion`)\cr target DLT probability during the trial.
#' @param dose_target_drt (`number`)\cr target dose estimate during the trial.
#' @param prob_target_eot (`proportion`)\cr target DLT probability at the end of the trial.
#' @param dose_target_eot (`number`)\cr target dose estimate at the end of the trial.
#' @param dose_mg (`number`)\cr the dose corresponding to the maximum gain.
#' @param max_gain (`number`)\cr the maximum gain estimate.
#' @param next_dose (`number`)\cr next best dose.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param data (`DataDual`)\cr the data object from which the dose grid will be fetched.
#' @param model (`ModelTox`)\cr the DLT model.
#' @param model_eff (`Effloglog`)\cr the efficacy model.
#'
#' @export
#'
h_next_best_mg_plot <- function(
  prob_target_drt,
  dose_target_drt,
  prob_target_eot,
  dose_target_eot,
  dose_mg,
  max_gain,
  next_dose,
  doselimit,
  data,
  model,
  model_eff
) {
  assert_probability(prob_target_drt)
  assert_number(dose_target_drt)
  assert_probability(prob_target_eot)
  assert_number(dose_target_eot)
  assert_number(dose_mg, na.ok = TRUE)
  assert_number(max_gain, na.ok = TRUE)
  assert_number(next_dose, na.ok = TRUE)
  assert_number(doselimit)
  assert_class(data, "Data")
  assert_class(model, "ModelTox")
  assert_class(model_eff, "Effloglog")

  dosegrid_range <- dose_grid_range(data)

  data_plot <- data.frame(
    dose = rep(data@doseGrid, 3),
    y = c(
      prob(dose = data@doseGrid, model = model),
      efficacy(dose = data@doseGrid, model = model_eff),
      gain(dose = data@doseGrid, model_dle = model, model_eff = model_eff)
    ),
    group = c(
      rep("p(DLE)", data@nGrid),
      rep("Expected Efficacy", data@nGrid),
      rep("Gain", data@nGrid)
    )
  )

  p <- ggplot(data = data_plot, aes(x = .data$dose, y = .data$y)) +
    geom_line(aes(group = group, color = group), linewidth = 1.5) +
    ggplot2::scale_colour_manual(
      name = "curves",
      values = c("blue", "green3", "red")
    ) +
    coord_cartesian(xlim = c(0, dosegrid_range[2])) +
    ylim(range(data_plot$y)) +
    xlab("Dose Level") +
    ylab("Values")

  if (
    h_in_range(dose_target_eot, range = dosegrid_range, bounds_closed = FALSE)
  ) {
    lab <- paste("TD", prob_target_eot * 100, "Estimate")
    p <- p +
      geom_point(
        data = data.frame(x = dose_target_eot, y = prob_target_eot),
        aes(x = .data$x, y = .data$y),
        colour = "violet",
        shape = 16,
        size = 8
      ) +
      annotate(
        geom = "text",
        label = lab,
        x = dose_target_eot - 1,
        y = 0.2,
        size = 5,
        colour = "violet"
      )
  }

  if (h_in_range(dose_mg, range = dosegrid_range, bounds_closed = FALSE)) {
    p <- p +
      geom_point(
        data = data.frame(x = dose_mg, y = max_gain),
        aes(x = .data$x, y = .data$y),
        colour = "green3",
        shape = 17,
        size = 8
      ) +
      annotate(
        "text",
        label = "Max Gain Estimate",
        x = dose_mg,
        y = max_gain - 0.1,
        size = 5,
        colour = "green3"
      )
  }

  if (
    h_in_range(dose_target_drt, range = dosegrid_range, bounds_closed = FALSE)
  ) {
    lab <- paste("TD", prob_target_drt * 100, "Estimate")
    p <- p +
      geom_point(
        data = data.frame(x = dose_target_drt, y = prob_target_drt),
        aes(x = .data$x, y = .data$y),
        colour = "orange",
        shape = 15,
        size = 8
      ) +
      annotate(
        geom = "text",
        label = lab,
        x = dose_target_drt + 25,
        y = prob_target_drt + 0.01,
        size = 5,
        colour = "orange"
      )
  }

  maxdoselimit <- min(doselimit, dosegrid_range[2])

  p +
    geom_vline(xintercept = maxdoselimit, colour = "brown", lwd = 1.1) +
    annotate(
      geom = "text",
      label = "Max",
      x = maxdoselimit - 2,
      y = max(data_plot$y),
      size = 5,
      angle = 90,
      vjust = -0.5,
      hjust = 0.5,
      colour = "brown"
    ) +
    geom_vline(xintercept = next_dose, colour = "purple", lwd = 1.1) +
    annotate(
      geom = "text",
      label = "Next",
      x = next_dose + 1,
      y = max(data_plot$y) - 0.05,
      size = 5,
      angle = 90,
      vjust = 1.5,
      hjust = 0.5,
      color = "purple"
    )
}

#' Building the Plot for `nextBest-NextBestMaxGainSamples` Method.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function which creates the plot for [`nextBest-NextBestMaxGainSamples()`] method.
#'
#' @param prob_target_drt (`proportion`)\cr target DLT probability during the trial.
#' @param dose_target_drt (`number`)\cr target dose estimate during the trial.
#' @param prob_target_eot (`proportion`)\cr target DLT probability at the end of the trial.
#' @param dose_target_eot (`number`)\cr target dose estimate at the end of the trial.
#' @param dose_mg (`number`)\cr the dose corresponding to the maximum gain.
#' @param dose_mg_samples (`numeric`)\cr for every sample, the dose (from the dose grid)
#'   that gives the maximum gain value.
#' @param next_dose (`number`)\cr next best dose.
#' @param doselimit (`number`)\cr the maximum allowed next dose.
#' @param dose_grid_range (`numeric`)\cr dose grid range.
#'
#' @export
#'
h_next_best_mgsamples_plot <- function(
  prob_target_drt,
  dose_target_drt,
  prob_target_eot,
  dose_target_eot,
  dose_mg,
  dose_mg_samples,
  next_dose,
  doselimit,
  dose_grid_range
) {
  assert_range(dose_grid_range, finite = TRUE, unique = FALSE)
  assert_probability(prob_target_drt)
  assert_number(dose_target_drt)
  assert_probability(prob_target_eot)
  assert_number(dose_target_eot)
  assert_number(dose_mg, na.ok = TRUE)
  assert_numeric(
    dose_mg_samples,
    lower = dose_grid_range[1],
    upper = dose_grid_range[2],
    finite = TRUE,
    any.missing = FALSE
  )
  assert_number(next_dose, na.ok = TRUE)
  assert_number(doselimit)

  p <- ggplot() +
    geom_histogram(
      data = data.frame(Gstar = dose_mg_samples),
      aes(x = .data$Gstar),
      fill = "darkgreen",
      colour = "green3",
      binwidth = 25
    ) +
    coord_cartesian(xlim = c(0, dose_grid_range[2])) +
    ylab("Posterior density")

  if (
    h_in_range(dose_target_drt, range = dose_grid_range, bounds_closed = FALSE)
  ) {
    lab <- paste("TD", prob_target_drt * 100, "Estimate")
    p <- p +
      geom_vline(xintercept = dose_target_drt, colour = "orange", lwd = 1.1) +
      annotate(
        geom = "text",
        label = lab,
        x = dose_target_drt,
        y = 0,
        hjust = -0.1,
        vjust = -20,
        size = 5,
        colour = "orange"
      )
  }

  if (
    h_in_range(dose_target_eot, range = dose_grid_range, bounds_closed = FALSE)
  ) {
    lab <- paste("TD", prob_target_eot * 100, "Estimate")
    p <- p +
      geom_vline(xintercept = dose_target_eot, colour = "violet", lwd = 1.1) +
      annotate(
        geom = "text",
        label = lab,
        x = dose_target_eot,
        y = 0,
        hjust = -0.1,
        vjust = -25,
        size = 5,
        colour = "violet"
      )
  }

  if (h_in_range(dose_mg, range = dose_grid_range, bounds_closed = FALSE)) {
    lab <- "Gstar Estimate"
    p <- p +
      geom_vline(xintercept = dose_mg, colour = "green", lwd = 1.1) +
      annotate(
        geom = "text",
        label = lab,
        x = dose_mg,
        y = 0,
        hjust = -0.1,
        vjust = -25,
        size = 5,
        colour = "green"
      )
  }

  maxdoselimit <- min(doselimit, dose_grid_range[2])

  p +
    geom_vline(xintercept = maxdoselimit, colour = "red", lwd = 1.1) +
    annotate(
      geom = "text",
      label = "Max",
      x = maxdoselimit,
      y = 0,
      hjust = +1,
      vjust = -35,
      colour = "red"
    ) +
    geom_vline(xintercept = next_dose, colour = "blue", lwd = 1.1) +
    annotate(
      geom = "text",
      label = "Next",
      x = next_dose,
      y = 0,
      hjust = 0.1,
      vjust = -30,
      colour = "blue"
    )
}

#' Check if the Doses in a Dose Matrix are Below the Dose Limit.
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Helper function that checks if the doses in a dose matrix are below the dose limit.
#'
#' @param dose_matrix (`matrix`)\cr a matrix with the doses of the two compounds (columns).
#' @param dose_limit (`matrix`)\cr a matrix with two columns: the first column
#'   contains the doses for compound 1 and the second column contains the
#'   corresponding dose limits for compound 2.
#' @return A logical vector indicating whether the doses in each row of the
#'   dose matrix are below the corresponding dose limits.
h_dose_combo_below_limit <- function(dose_matrix, dose_limit) {
  apply(
    dose_matrix,
    MARGIN = 1L,
    FUN = function(doses) {
      # We use numeric tolerance matching here
      # because the doses could be generated from a
      # grid and we want to avoid issues with floating point precision.
      idx <- which(
        abs(doses[1L] - dose_limit[, 1L]) < sqrt(.Machine$double.eps)
      )
      if (length(idx) == 0L) {
        FALSE
      } else {
        assert_length(idx, 1L)
        if (is.na(dose_limit[idx, 2L])) {
          FALSE
        } else {
          doses[2L] <= dose_limit[idx, 2L]
        }
      }
    }
  )
}
