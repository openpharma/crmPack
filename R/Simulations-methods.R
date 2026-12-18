#' @include Simulations-class.R
#' @include helpers.R
#' @include helpers_rules.R
NULL

# h_plot_simulation_trajectory ----

#' Helper Function to Create Trajectory Plot
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Creates a trajectory plot showing dose level statistics across patients.
#'
#' @param sim_doses (`list`)\cr list of simulated doses per trial.
#' @param dose_grid (`numeric`)\cr dose grid used for y-axis tick positions.
#' @param max_patients (`integer`)\cr maximum number of patients.
#' @param has_placebo (`flag`)\cr whether the design includes placebo.
#' @param dose_scale (`string`)\cr dose-axis scale, one of `"auto"`, `"linear"`,
#'   or `"log"`. `"auto"` uses a linear scale for this plot. The log scale
#'   requires all doses to be strictly positive.
#' @param axis_ticks (`string`)\cr y-axis tick positions, either at each
#'   dose-grid value (`"dosegrid"`, the default) or at regular positions selected
#'   by `ggplot2` (`"regular"`).
#' @param patient_breaks (`numeric` or `NULL`)\cr exact patient positions for
#'   x-axis ticks and the statistics displayed by diagonal ribbons or intervals.
#'   A single value selects just that position. If `NULL` (the default), all
#'   patient positions are summarized and `ggplot2` selects the ticks.
#' @param trajectory_style (`string`)\cr trajectory geometry: `"diagonal"`
#'   (default) joins the selected patient statistics with straight ribbons,
#'   `"step"` uses stepped ribbons at every patient number, and `"intervals"`
#'   shows full-range and interquartile-range lines with median points at the
#'   selected patient positions.
#'
#' @param sim_positions (`list` or `NULL`)\cr original patient IDs for each
#'   trial's doses. When supplied, summaries retain these positions.
#' @return A `ggplot` object.
#'
#' @keywords internal
h_plot_simulation_trajectory <- function(
  sim_doses,
  dose_grid,
  max_patients,
  has_placebo,
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("dosegrid", "regular"),
  patient_breaks = NULL,
  trajectory_style = c("diagonal", "step", "intervals"),
  sim_positions = NULL
) {
  trajectory_style <- match.arg(trajectory_style)
  dose_scale <- match.arg(dose_scale)
  axis_ticks <- match.arg(axis_ticks)
  if (!is.null(patient_breaks)) {
    assert_integerish(
      patient_breaks,
      min.len = 1L,
      lower = 1,
      unique = TRUE,
      any.missing = FALSE
    )
  }
  if (identical(dose_scale, "auto")) {
    dose_scale <- "linear"
  }
  if (
    identical(dose_scale, "log") &&
      (any(unlist(sim_doses) <= 0) || any(dose_grid <= 0))
  ) {
    stop(
      "`dose_scale = \"log\"` requires all doses to be strictly positive.",
      call. = FALSE
    )
  }

  # Create matrix of simulated dose trajectories.
  sim_doses_mat <- matrix(
    data = NA,
    nrow = length(sim_doses),
    ncol = max_patients
  )

  for (i in seq_along(sim_doses)) {
    positions <- if (is.null(sim_positions)) {
      seq_along(sim_doses[[i]])
    } else {
      sim_positions[[i]]
    }
    sim_doses_mat[i, positions] <- sim_doses[[i]]
  }

  # Extract statistics.
  trajectory_quantiles <- t(
    apply(sim_doses_mat, 2L, quantile, na.rm = TRUE)
  )
  traj_df <- data.frame(
    patient = seq_len(max_patients),
    minimum = trajectory_quantiles[, 1L],
    lower_quartile = trajectory_quantiles[, 2L],
    median = trajectory_quantiles[, 3L],
    upper_quartile = trajectory_quantiles[, 4L],
    maximum = trajectory_quantiles[, 5L]
  )

  if (!is.null(patient_breaks)) {
    patient_breaks <- sort(patient_breaks[patient_breaks <= max_patients])
    if (length(patient_breaks) == 0L) {
      patient_breaks <- max_patients
    }
  }

  # Use cohort boundaries (or supplied patient positions) for ribbons and intervals.
  ribbon_df <- if (is.null(patient_breaks)) {
    traj_df
  } else {
    traj_df[patient_breaks, , drop = FALSE]
  }

  # Steps retain statistics at every patient. Repeated endpoints make both
  # ribbon edges step together.
  if (identical(trajectory_style, "step")) {
    previous <- pmax(1L, seq_len(max_patients) - 1L)
    ribbon_df <- traj_df[as.vector(rbind(previous, seq_len(max_patients))), ]
    ribbon_df$patient <- rep(seq_len(max_patients), each = 2L)
  }

  if (!is.null(sim_positions)) {
    # Missing IDs belong to the other group, rather than to a new patient count.
    ribbon_df <- ribbon_df[!is.na(ribbon_df$median), , drop = FALSE]
  }

  # Create plot title.
  my_title <- if (has_placebo) {
    "Patient (placebo were excluded)"
  } else {
    "Patient"
  }

  # Create and return plot.
  plot <- if (identical(trajectory_style, "intervals")) {
    ggplot(ribbon_df, aes(x = .data$patient)) +
      geom_linerange(
        aes(
          ymin = .data$minimum,
          ymax = .data$maximum,
          colour = "Minimum-maximum range"
        ),
        linewidth = 0.7
      ) +
      geom_linerange(
        aes(
          ymin = .data$lower_quartile,
          ymax = .data$upper_quartile,
          colour = "Interquartile range"
        ),
        linewidth = 3
      ) +
      geom_point(aes(y = .data$median, colour = "Median"), size = 2)
  } else {
    ggplot() +
      geom_ribbon(
        aes(
          x = .data$patient,
          ymin = .data$minimum,
          ymax = .data$maximum,
          fill = "Minimum-maximum range"
        ),
        data = ribbon_df
      ) +
      geom_ribbon(
        aes(
          x = .data$patient,
          ymin = .data$lower_quartile,
          ymax = .data$upper_quartile,
          fill = "Interquartile range"
        ),
        data = ribbon_df
      ) +
      geom_line(
        aes(
          x = .data$patient,
          y = .data$median,
          colour = "Median"
        ),
        linewidth = 1.2,
        data = ribbon_df
      )
  }
  plot <- plot +
    (if (!identical(trajectory_style, "intervals")) {
      scale_fill_manual(
        name = NULL,
        values = c(
          "Minimum-maximum range" = "#C6DBEF",
          "Interquartile range" = "#6BAED6"
        ),
        guide = guide_legend(order = 1L)
      )
    }) +
    scale_colour_manual(
      name = NULL,
      values = if (identical(trajectory_style, "intervals")) {
        c(
          "Minimum-maximum range" = "#C6DBEF",
          "Interquartile range" = "#6BAED6",
          "Median" = "#08519C"
        )
      } else {
        c("Median" = "#08519C")
      },
      guide = guide_legend(order = 2L)
    ) +
    xlab(my_title) +
    ylab("Dose Level") +
    theme(panel.grid.minor = element_blank())

  if (!is.null(patient_breaks)) {
    plot <- plot +
      scale_x_continuous(
        breaks = patient_breaks
      )
  }

  if (identical(dose_scale, "log")) {
    if (identical(axis_ticks, "dosegrid")) {
      plot +
        scale_y_log10(
          breaks = dose_grid,
          labels = h_dose_axis_labels
        )
    } else {
      plot + scale_y_log10()
    }
  } else if (identical(axis_ticks, "dosegrid")) {
    plot +
      scale_y_continuous(
        breaks = dose_grid,
        labels = h_dose_axis_labels
      )
  } else {
    plot
  }
}

# h_plot_doses_tried ----

#' Helper Function to Create Doses Tried Plot
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Creates a lollipop or bar plot showing the proportion of patients treated at
#' each dose across all simulated trials.
#'
#' @param sim_doses (`list`)\cr list of simulated doses per trial.
#' @param dose_grid (`numeric`)\cr dose grid.
#' @param prob_plot_type (`string`)\cr plot geometry, either `"lollipop"` or
#'   `"bar"`.
#' @param dose_scale (`string`)\cr dose-axis scale, one of `"auto"`, `"linear"`,
#'   or `"log"`. With bars, `"auto"` switches to a log scale when equal-width
#'   bars would overlap. The log scale requires all doses to be strictly
#'   positive.
#' @param axis_ticks (`string`)\cr x-axis tick positions, either at each
#'   dose-grid value (`"dosegrid"`, the default) or at regular positions selected
#'   by `ggplot2` (`"regular"`).
#'
#' @return A `ggplot` object.
#'
#' @keywords internal
h_plot_doses_tried <- function(
  sim_doses,
  dose_grid,
  prob_plot_type = c("lollipop", "bar"),
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("dosegrid", "regular")
) {
  prob_plot_type <- match.arg(prob_plot_type)
  dose_scale <- match.arg(dose_scale)
  axis_ticks <- match.arg(axis_ticks)

  # Derive the proportion of patients at each dose across all simulations.
  counts <- h_report_dose_counts(sim_doses, dose_grid)
  total <- sum(counts)
  average_dose_dist <- if (total > 0L) {
    rowSums(counts) / total
  } else {
    rep(0, length(dose_grid))
  }

  if (identical(dose_scale, "auto")) {
    dose_scale <- "linear"
    if (identical(prob_plot_type, "bar") && length(dose_grid) > 2L) {
      dose_diff <- diff(dose_grid)
      equal_bar_width <- median(dose_diff) / 2
      if (any(dose_diff < equal_bar_width)) {
        if (any(dose_grid <= 0)) {
          stop(
            paste0(
              "Automatic log scaling for overlapping bars requires all ",
              "doses to be strictly positive. Use `prob_plot_type = ",
              "\"lollipop\"` or set `dose_scale = \"linear\"`."
            ),
            call. = FALSE
          )
        }
        dose_scale <- "log"
      }
    }
  }

  plot <- h_next_best_probability_plot(
    dose_grid = dose_grid,
    probability = average_dose_dist,
    description = "Proportion of patients [%]",
    colour = "grey35",
    prob_plot_type = prob_plot_type,
    dose_scale = dose_scale,
    axis_ticks = axis_ticks,
    axis_text_angle = ifelse(axis_ticks == "dosegrid", 45, 0),
    fixed_y_axis = FALSE
  ) +
    xlab("Dose level")

  if (identical(axis_ticks, "dosegrid")) {
    plot + theme(panel.grid.minor = element_blank())
  } else {
    plot
  }
}

# h_plot_combo_evolution ----

#' Helper Function to Plot 2D Combination Evolution
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Creates a 2D combination-plane plot with arrows showing step-to-step
#' dose transitions aggregated across simulations.
#'
#' @param sim_data (`list`)
#'   list of [`DataCombo`] objects.
#'
#' @return A `ggplot` object.
#'
#' @keywords internal
h_plot_combo_evolution <- function(sim_data) {
  nsim <- length(sim_data)
  drug1 <- sim_data[[1L]]@drugNames[1L]
  drug2 <- sim_data[[1L]]@drugNames[2L]

  # Patient-level summary over all simulations.
  pat_df <- do.call(
    rbind,
    lapply(seq_along(sim_data), function(i) {
      d <- sim_data[[i]]
      data.frame(
        sim = i,
        cohort = d@cohort,
        dose1 = d@x[, 1L],
        dose2 = d@x[, 2L],
        y = d@y
      )
    })
  )

  summary_n <- stats::aggregate(y ~ dose1 + dose2, data = pat_df, FUN = length)
  names(summary_n)[3L] <- "n_patients"
  summary_dlt <- stats::aggregate(y ~ dose1 + dose2, data = pat_df, FUN = sum)
  names(summary_dlt)[3L] <- "n_dlt"
  summary_df <- merge(
    summary_n,
    summary_dlt,
    by = c("dose1", "dose2"),
    sort = TRUE
  )
  summary_df$dlt_rate <- with(summary_df, n_dlt / n_patients)

  # Step-level path over all simulations based on dose changes in patient order.
  path_df <- do.call(
    rbind,
    lapply(seq_along(sim_data), function(i) {
      d <- sim_data[[i]]
      if (d@nObs == 0L) {
        return(NULL)
      }
      d_ord <- data.frame(
        patient = seq_len(d@nObs),
        dose1 = d@x[, 1L],
        dose2 = d@x[, 2L],
        y = d@y
      )
      # Keep only dose-change points so transitions are visible even if
      # cohort IDs are not informative.
      changed <- c(
        TRUE,
        (diff(d_ord$dose1) != 0) | (diff(d_ord$dose2) != 0)
      )
      step_df <- d_ord[changed, c("dose1", "dose2")]
      step_df$step <- seq_len(nrow(step_df))
      step_df$sim <- i
      step_df
    })
  )

  if (is.null(path_df) || nrow(path_df) == 0L) {
    path_df <- data.frame(
      dose1 = numeric(0),
      dose2 = numeric(0),
      step = integer(0),
      sim = integer(0)
    )
  }

  # Aggregate transitions from step s to s+1 across simulations.
  transition_df <- do.call(
    rbind,
    lapply(split(path_df, path_df$sim), function(sdf) {
      sdf <- sdf[order(sdf$step), ]
      if (nrow(sdf) < 2L) {
        return(NULL)
      }
      data.frame(
        x = sdf$dose1[-nrow(sdf)],
        y = sdf$dose2[-nrow(sdf)],
        xend = sdf$dose1[-1L],
        yend = sdf$dose2[-1L]
      )
    })
  )

  if (is.null(transition_df) || nrow(transition_df) == 0L) {
    transition_sum <- data.frame(
      x = numeric(0),
      y = numeric(0),
      xend = numeric(0),
      yend = numeric(0),
      avg_transitions = numeric(0)
    )
  } else {
    transition_sum <- stats::aggregate(
      rep(1L, nrow(transition_df)) ~ x + y + xend + yend,
      data = transition_df,
      FUN = sum
    )
    names(transition_sum)[5L] <- "n_transitions"
    # Average number of transitions across simulations.
    transition_sum$avg_transitions <- transition_sum$n_transitions / nsim
  }

  # Median step hint for each treated combination.
  step_hint <- stats::aggregate(
    step ~ dose1 + dose2,
    data = path_df,
    FUN = median
  )
  names(step_hint)[3L] <- "median_step"
  summary_df <- merge(
    summary_df,
    step_hint,
    by = c("dose1", "dose2"),
    all.x = TRUE
  )
  # Compute average patients across simulations.
  summary_df$avg_patients <- summary_df$n_patients / nsim
  summary_df$avg_dlt <- summary_df$n_dlt / nsim
  summary_df$label <- paste0(
    round(summary_df$avg_dlt, 1),
    "/",
    round(summary_df$avg_patients, 1),
    " | s",
    round(summary_df$median_step)
  )

  grid_df <- expand.grid(
    dose1 = sim_data[[1L]]@doseGrid[[drug1]],
    dose2 = sim_data[[1L]]@doseGrid[[drug2]]
  )

  ggplot(grid_df, aes(x = .data$dose1, y = .data$dose2)) +
    geom_point(shape = 4, size = 3, colour = "grey85") +
    geom_segment(
      data = transition_sum,
      aes(
        x = .data$x,
        y = .data$y,
        xend = .data$xend,
        yend = .data$yend,
        linewidth = .data$avg_transitions
      ),
      inherit.aes = FALSE,
      colour = "grey45",
      arrow = grid::arrow(length = grid::unit(2.5, "mm"), type = "closed"),
      alpha = 0.8
    ) +
    geom_point(
      data = summary_df,
      aes(size = .data$avg_patients),
      shape = 21,
      colour = "black",
      fill = "lightgrey",
      stroke = 0.6
    ) +
    geom_text(
      data = summary_df,
      aes(label = .data$label),
      size = 3,
      colour = "black",
      vjust = -1
    ) +
    scale_size_continuous(name = "Avg Patients") +
    scale_linewidth_continuous(name = "Avg Transitions") +
    scale_x_continuous(
      breaks = sim_data[[1L]]@doseGrid[[drug1]],
      minor_breaks = NULL
    ) +
    scale_y_continuous(
      breaks = sim_data[[1L]]@doseGrid[[drug2]],
      minor_breaks = NULL
    ) +
    xlab(drug1) +
    ylab(drug2) +
    ggtitle("Combination Evolution Plane")
}

#' Overlay Simulation Plots by Patient Group
#'
#' @param plots (`list`)\cr non-backfill and backfill ggplots with matching layers.
#' @param doses (`flag`)\cr whether dose geometries should be placed side by side.
#' @param dashed_backfill (`flag`)\cr whether backfill curves use dashed lines.
#' @return A `ggplot` with a patient-group legend.
#' @keywords internal
h_overlay_backfill_plots <- function(
  plots,
  doses = FALSE,
  dashed_backfill = FALSE
) {
  labels <- c("Non-backfill", "Backfill")
  label_data <- function(data, group) {
    data$patient_group <- factor(rep(group, nrow(data)), levels = labels)
    data
  }
  result <- plots[[1L]]
  if (is.data.frame(result$data)) {
    result$data <- do.call(
      rbind,
      Map(label_data, lapply(plots, `[[`, "data"), labels)
    )
  }
  for (i in seq_along(result$layers)) {
    layer <- result$layers[[i]]
    if (is.data.frame(layer$data)) {
      layer$data <- do.call(
        rbind,
        Map(label_data, lapply(plots, function(p) p$layers[[i]]$data), labels)
      )
    }
    layer$mapping$group <- ggplot2::aes(group = .data$patient_group)$group
    layer$mapping$colour <- ggplot2::aes(colour = .data$patient_group)$colour
    layer$aes_params$colour <- NULL
    if (dashed_backfill && !doses && inherits(layer$geom, "GeomPath")) {
      layer$mapping$linetype <- ggplot2::aes(
        linetype = .data$patient_group
      )$linetype
      layer$aes_params$linetype <- NULL
    }
    if (any(c("fill") %in% layer$geom$aesthetics())) {
      layer$mapping$fill <- ggplot2::aes(fill = .data$patient_group)$fill
      layer$aes_params$fill <- NULL
    }
    if (inherits(layer$geom, "GeomRibbon")) {
      layer$aes_params$alpha <- if (i == 1L) 0.12 else 0.3
      layer$mapping$colour <- NULL
      layer$aes_params$colour <- NA
    }
    # Shift dose marks symmetrically in axis space, keeping log bars valid.
    if (doses) {
      scale <- result$scales$get_scales("x")
      trans <- if (is.null(scale)) {
        list(transform = identity, inverse = identity)
      } else {
        scale$trans
      }
      data <- layer$data
      if ("Dose" %in% names(data)) {
        positions <- sort(unique(trans$transform(data$Dose)))
        width <- if (length(positions) > 1L) min(diff(positions)) / 4 else 0.25
        offset <- ifelse(
          data$patient_group == labels[1L],
          -width / 2,
          width / 2
        )
        data$Dose <- trans$inverse(trans$transform(data$Dose) + offset)
        if (!is.null(layer$geom_params$width)) layer$geom_params$width <- width
      } else if (all(c("xmin", "xmax") %in% names(data))) {
        mid <- (trans$transform(data$xmin) + trans$transform(data$xmax)) / 2
        left <- data$patient_group == labels[1L]
        data$xmax[left] <- trans$inverse(mid[left])
        data$xmin[!left] <- trans$inverse(mid[!left])
      }
      layer$data <- data
    }
    result$layers[[i]] <- layer
  }
  # Replace the statistical colour scales with a consistent group legend.
  result$scales$scales <- Filter(
    function(s) {
      !any(s$aesthetics %in% c("colour", "fill"))
    },
    result$scales$scales
  )
  x_scales <- lapply(plots, function(p) p$scales$get_scales("x"))
  if (
    all(vapply(
      x_scales,
      function(s) !is.null(s) && is.numeric(s$breaks),
      logical(1)
    ))
  ) {
    x_scale <- result$scales$get_scales("x")
    x_scale$breaks <- sort(unique(unlist(lapply(x_scales, `[[`, "breaks"))))
    limits <- unlist(lapply(x_scales, `[[`, "limits"))
    if (length(limits)) x_scale$limits <- range(limits)
  }
  colours <- c("Non-backfill" = "#08519C", "Backfill" = "#D95F02")
  result +
    ggplot2::scale_colour_manual(
      name = "Patients",
      values = colours,
      drop = FALSE
    ) +
    ggplot2::scale_fill_manual(
      name = "Patients",
      values = colours,
      drop = FALSE
    ) +
    (if (dashed_backfill && !doses) {
      ggplot2::scale_linetype_manual(
        name = "Patients",
        values = c("Non-backfill" = "solid", "Backfill" = "dashed"),
        drop = FALSE
      )
    })
}

# plot-GeneralSimulations ----

#' Plot `GeneralSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize the simulations with plots.
#'
#' This plot method can be applied to [`GeneralSimulations`] objects in order
#' to summarize them graphically. Possible `type`s of plots at the moment are:
#' \describe{
#'   \item{trajectory}{Summary of the trajectory of the simulated trials}
#'   \item{dosesTried}{Average proportions of the doses tested in patients}
#'   \item{trialsurvival}{Percentage of simulated trials reaching at least each
#'     patient number, shown as a step curve from 0 to 100 percent}
#' }
#' All three components are shown by default. Select any subset with `type`.
#' When both patient-based components are selected, `trialsurvival` is placed
#' below `trajectory`, with aligned patient axes. `dosesTried` is placed to the
#' right when selected alongside another component. Placebo patients are excluded
#' from the patient counts for both `trajectory` and `trialsurvival`.
#'
#' @param x (`GeneralSimulations`)\cr the object we want to plot from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the type of plots you want to obtain.
#' @param prob_plot_type (`string`)\cr for the doses tried plot, use a
#'   `"lollipop"` (default) or `"bar"` geometry.
#' @param dose_scale (`string`)\cr for dose axes, use `"auto"` (default),
#'   `"linear"`, or `"log"`. Automatic scaling is linear except when equal-width
#'   bars would overlap, in which case the doses tried x-axis uses log10. The
#'   trajectory y-axis uses log10 only when explicitly requested. Log scaling
#'   requires all doses to be strictly positive.
#' @param axis_ticks (`string`)\cr place dose-axis ticks at each dose-grid value
#'   (`"dosegrid"`, the default) or at regular positions selected by `ggplot2`
#'   (`"regular"`). This controls the trajectory y-axis and doses tried x-axis.
#' @param patient_scale (`numeric` or `NULL`)\cr patient positions for the
#'   trajectory and trial-survival x-axis ticks. By default, observed cumulative
#'   active-treatment cohort sizes are used. In `include_backfill = "separate"`,
#'   these are the original IDs at the ends of the selected groups' cohorts.
#'   A single supplied value is an equally spaced interval (for example, `3`
#'   selects 3, 6, 9, ...); a vector supplies the exact positions. These positions
#'   also select statistics for the `"diagonal"` and `"intervals"` trajectory
#'   styles. The `"step"` style uses every patient position. Survival calculations
#'   are unaffected by this argument. Positions refer to original IDs in
#'   `"separate"` and within-group patient numbers in `"separate-number"`.
#' @param trajectory_style (`string`)\cr how to display the trajectory:
#'   `"diagonal"` (default) draws straight ribbons between the patient positions
#'   selected by `patient_scale`; `"step"` draws stepped ribbons using statistics
#'   at every patient number; `"intervals"` draws a thin minimum-to-maximum line,
#'   a thick interquartile-range line, and a median point at each selected patient
#'   position. By default, intervals are shown only at observed cumulative
#'   active-treatment cohort sizes, rather than at every integer patient number.
#'   All styles summarize observed doses at the corresponding patient position;
#'   trials without a patient in that group at that position do not contribute.
#' @param include_backfill (`string`)\cr how to handle backfill patients:
#'   `"pooled"` (default) includes them with non-backfill patients; `"no"`
#'   excludes them; `"separate"` overlays the two groups using original patient
#'   IDs; `"separate-number"` overlays them using patient numbers starting at 1
#'   within each group in each trial. See Details for the group summaries.
#' @param ... additional arguments without method dispatch.
#'
#' @details
#' Both separate modes use blue for non-backfill patients and orange for backfill
#' patients, with a patient-group legend. Backfill trajectory and survival curves
#' are dashed in `"separate-number"`. The dose-proportion panel is identical for
#' both modes: each group's proportions use its own total patient count across
#' all trials. Placebo patients are included in dose proportions, but excluded
#' from trajectories and trial survival.
#'
#' In `"separate"`, trajectories retain the original patient IDs, including gaps
#' from placebo or the other group. IDs must be positive integers and represent
#' enrollment order for this interpretation. IDs indicate enrollment order, not
#' elapsed time. In `"separate-number"`, active-treatment patients are numbered
#' from 1 within each group and trial, in stored observation order. Default
#' trajectory summaries are drawn at cohort endpoints, so the first displayed
#' point can be later than the first patient; use `patient_scale = 1` to display
#' every observed patient position.
#'
#' Each separate trial-survival curve conditions on trials enrolling at least one
#' active-treatment patient in that group. It starts at the group's earliest
#' observed position and 100 percent, then shows the proportion whose last patient
#' position in that group is at least the displayed position. For `"separate"`,
#' trials with later group enrollment are included in this fixed denominator from
#' the beginning of the curve. For `"separate-number"`, each curve starts at 1.
#' Trials without patients in a group do not contribute to that group's survival
#' denominator; an entirely empty group has no trajectory or survival curve.
#' In `"pooled"` and `"no"`, trial survival uses all trials as its denominator.
#'
#' Trajectory ribbons show the full range (lighter) and interquartile range
#' (darker), with median lines. The `"intervals"` style uses a thin full-range
#' line, thick interquartile-range line, and median point. Group summaries at a
#' position use only trials with a patient from that group at that position.
#'
#' @return A single `ggplot` object if a single plot is
#'   asked for, otherwise a `gtable` object.
#'
#' @aliases plot-GeneralSimulations-missing
#' @example examples/Simulations-method-plotSIMsingle.R
#' @example examples/Simulations-method-plot-backfill.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "GeneralSimulations",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c("trajectory", "dosesTried", "trialsurvival"),
    prob_plot_type = c("lollipop", "bar"),
    dose_scale = c("auto", "linear", "log"),
    axis_ticks = c("dosegrid", "regular"),
    patient_scale = NULL,
    trajectory_style = c("diagonal", "step", "intervals"),
    include_backfill = c("pooled", "no", "separate", "separate-number"),
    ...
  ) {
    # Validate arguments.
    include_backfill <- match.arg(include_backfill)
    trajectory_style <- match.arg(trajectory_style)
    type <- match.arg(type, several.ok = TRUE)
    prob_plot_type <- match.arg(prob_plot_type)
    dose_scale <- match.arg(dose_scale)
    axis_ticks <- match.arg(axis_ticks)
    assert_character(type, min.len = 1)

    separate_groups <- include_backfill %in% c("separate", "separate-number")
    groups <- if (separate_groups) c("no", "backfill") else include_backfill
    supplied_patient_scale <- patient_scale
    # Supplied positions share one range across the overlaid groups.
    if (include_backfill == "separate-number" && !is.null(patient_scale)) {
      combined_max_patients <- max(
        1L,
        vapply(
          x@data,
          function(d) {
            active <- if (d@placebo) {
              d@x != d@doseGrid[1L]
            } else {
              rep(TRUE, length(d@x))
            }
            backfilled <- if (methods::.hasSlot(d, "backfilled")) {
              d@backfilled
            } else {
              rep(FALSE, length(d@x))
            }
            max(sum(active & backfilled), sum(active & !backfilled))
          },
          numeric(1)
        )
      )
    }
    grouped_plots <- lapply(groups, function(group) {
      patient_scale <- supplied_patient_scale
      selected <- lapply(x@data, function(d) {
        backfilled <- if (methods::.hasSlot(d, "backfilled")) {
          d@backfilled
        } else {
          rep(FALSE, length(d@x))
        }
        switch(
          group,
          pooled = rep(TRUE, length(d@x)),
          no = !backfilled,
          backfill = backfilled
        )
      })
      # Start the plot list.
      plot_list <- list()
      plot_index <- 0L

      # Summary of the trajectories.
      if (any(c("trajectory", "trialsurvival") %in% type)) {
        # If design with placebo, then exclude placebo patients.
        if (x@data[[1]]@placebo) {
          pl <- x@data[[1]]@doseGrid[1]
          sim_doses <- Map(
            function(y, keep) {
              y@x[keep & y@x != pl]
            },
            x@data,
            selected
          )
          sim_cohorts <- Map(
            function(y, keep) {
              y@cohort[keep & y@x != pl]
            },
            x@data,
            selected
          )
        } else {
          sim_doses <- Map(function(d, keep) d@x[keep], x@data, selected)
          sim_cohorts <- Map(function(d, keep) d@cohort[keep], x@data, selected)
        }

        sim_positions <- NULL
        if (include_backfill == "separate") {
          sim_positions <- Map(
            function(d, keep) {
              active <- if (d@placebo) {
                d@x != d@doseGrid[1L]
              } else {
                rep(TRUE, length(d@x))
              }
              d@ID[keep & active]
            },
            x@data,
            selected
          )
          all_positions <- lapply(x@data, function(d) {
            active <- if (d@placebo) {
              d@x != d@doseGrid[1L]
            } else {
              rep(TRUE, length(d@x))
            }
            d@ID[active]
          })
          assert_integerish(
            unlist(all_positions),
            lower = 1,
            any.missing = FALSE
          )
          if (is.null(patient_scale)) {
            patient_scale <- sort(unique(unlist(Map(
              function(ids, cohorts) {
                ids[cumsum(rle(cohorts)$lengths)]
              },
              sim_positions,
              sim_cohorts
            ))))
          }
        }

        if (include_backfill == "separate-number") {
          sim_positions <- lapply(sim_doses, seq_along)
        }

        if (is.null(patient_scale)) {
          patient_scale <- sort(unique(unlist(lapply(
            sim_cohorts,
            function(z) cumsum(rle(z)$lengths)
          ))))
        }

        max_patients <- if (include_backfill == "separate") {
          max(1L, unlist(all_positions))
        } else if (
          include_backfill == "separate-number" &&
            !is.null(supplied_patient_scale)
        ) {
          combined_max_patients
        } else {
          max(1L, lengths(sim_doses))
        }
        trajectory_dose_grid <- if (x@data[[1]]@placebo) {
          x@data[[1]]@doseGrid[-1L]
        } else {
          x@data[[1]]@doseGrid
        }

        if (length(patient_scale) == 0L) {
          patient_scale <- max_patients
        }

        assert_integerish(
          patient_scale,
          min.len = 1L,
          lower = 1,
          unique = TRUE,
          any.missing = FALSE
        )
        if (length(patient_scale) == 1L) {
          patient_scale <- if (patient_scale <= max_patients) {
            seq.int(patient_scale, max_patients, by = patient_scale)
          } else {
            max_patients
          }
        } else {
          patient_scale <- sort(patient_scale[patient_scale <= max_patients])
          if (length(patient_scale) == 0L) {
            patient_scale <- max_patients
          }
        }
      }

      if ("trajectory" %in% type) {
        # Create trajectory plot.
        plot_list[[plot_index <- plot_index + 1L]] <-
          h_plot_simulation_trajectory(
            sim_doses = sim_doses,
            dose_grid = trajectory_dose_grid,
            max_patients = max_patients,
            has_placebo = x@data[[1]]@placebo,
            dose_scale = dose_scale,
            axis_ticks = axis_ticks,
            patient_breaks = patient_scale,
            trajectory_style = trajectory_style,
            sim_positions = sim_positions
          )
      }

      if ("trialsurvival" %in% type) {
        if (separate_groups) {
          # Condition on enrollment, using original IDs or group-relative numbers.
          enrolled_positions <- sim_positions[lengths(sim_positions) > 0L]
          trial_sizes <- vapply(enrolled_positions, max, numeric(1))
          patients <- if (length(trial_sizes)) {
            seq.int(min(unlist(enrolled_positions)), max(trial_sizes))
          } else {
            integer()
          }
        } else {
          trial_sizes <- lengths(sim_doses)
          patients <- seq_len(max_patients)
        }
        survival_df <- data.frame(
          patient = patients,
          proportion = vapply(
            patients,
            function(n) mean(trial_sizes >= n),
            numeric(1)
          )
        )
        plot_list[[plot_index <- plot_index + 1L]] <-
          ggplot(survival_df, aes(x = .data$patient, y = .data$proportion)) +
          geom_step(
            direction = if (separate_groups) "hv" else "vh",
            colour = "#08519C",
            linewidth = 1.2
          ) +
          (if (separate_groups) {
            geom_point(
              data = survival_df[
                seq_len(nrow(survival_df)) %in% c(1L, nrow(survival_df)),
                ,
                drop = FALSE
              ],
              colour = "#08519C",
              size = 1.8
            )
          }) +
          scale_x_continuous(
            limits = c(1, max_patients),
            breaks = patient_scale
          ) +
          scale_y_continuous(
            limits = c(0, 1),
            breaks = seq(0, 1, by = 0.25),
            labels = function(z) 100 * z
          ) +
          xlab(
            if (x@data[[1]]@placebo) {
              "Patient (placebo were excluded)"
            } else {
              "Patient"
            }
          ) +
          ylab(
            if (separate_groups) {
              if (include_backfill == "separate") {
                "Trials enrolling group and reaching patient ID [%]"
              } else {
                "Trials enrolling group and reaching patient number [%]"
              }
            } else {
              "Simulated trials reaching patient [%]"
            }
          ) +
          theme(panel.grid.minor = element_blank())
      }

      # Average distribution of the doses tried.
      if ("dosesTried" %in% type) {
        # Get the doses tried.
        sim_doses <- Map(function(d, keep) d@x[keep], x@data, selected)

        # Create doses tried plot.
        plot_list[[plot_index <- plot_index + 1L]] <-
          h_plot_doses_tried(
            sim_doses = sim_doses,
            dose_grid = x@data[[1]]@doseGrid,
            prob_plot_type = prob_plot_type,
            dose_scale = dose_scale,
            axis_ticks = axis_ticks
          )
      }

      attr(plot_list, "max_patients") <- if (
        any(c("trajectory", "trialsurvival") %in% type)
      ) {
        max_patients
      } else {
        NULL
      }
      plot_list
    })
    plot_list <- grouped_plots[[1L]]
    if (separate_groups) {
      plot_list <- lapply(seq_along(plot_list), function(i) {
        component <- c("trajectory", "trialsurvival", "dosesTried")[
          c("trajectory", "trialsurvival", "dosesTried") %in% type
        ][i]
        plot <- h_overlay_backfill_plots(
          lapply(grouped_plots, `[[`, i),
          doses = component == "dosesTried",
          dashed_backfill = include_backfill == "separate-number"
        )
        if (component != "dosesTried") {
          plot <- plot +
            xlab(
              if (include_backfill == "separate") {
                "Patient ID"
              } else {
                "Patient number within group"
              }
            )
        }
        plot
      })
    }
    if (any(c("trajectory", "trialsurvival") %in% type)) {
      max_patients <- max(vapply(
        grouped_plots,
        attr,
        numeric(1),
        "max_patients"
      ))
    }

    # Return plot(s).
    if (identical(length(plot_list), 1L)) {
      # Just return single plot.
      plot_list[[1L]]
    } else {
      # Align patient axes and stack survival below the trajectory.
      if (all(c("trajectory", "trialsurvival") %in% type)) {
        patient_axis <- plot_list[[1L]]$scales$get_scales("x")
        patient_axis$limits <- c(1, max_patients)
        patient_grobs <- lapply(plot_list[1:2], ggplotGrob)
        shared_widths <- grid::unit.pmax(
          patient_grobs[[1L]]$widths,
          patient_grobs[[2L]]$widths
        )
        patient_grobs[[1L]]$widths <- shared_widths
        patient_grobs[[2L]]$widths <- shared_widths
        patient_plot <- gridExtra::arrangeGrob(
          grobs = patient_grobs,
          ncol = 1
        )
        if ("dosesTried" %in% type) {
          gridExtra::arrangeGrob(patient_plot, plot_list[[3L]], nrow = 1)
        } else {
          patient_plot
        }
      } else {
        do.call(gridExtra::arrangeGrob, c(plot_list, list(nrow = 1)))
      }
    }
  }
)

# plot-ComboSimulations ----

#' Plot `ComboSimulations`
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Summarize two-drug combination simulations with plots.
#'
#' This plot method can be applied to [`ComboSimulations`] objects. Possible
#' `type`s of plots are:
#' \describe{
#'   \item{trajectory}{Summary of simulated dose trajectories for each drug}
#'   \item{dosesTried}{Average proportions of tested doses for each drug}
#'   \item{trajectory2D}{2D dose-plane evolution with arrows for dose transitions,
#'     and labels showing DLTs/patients plus a step index hint}
#' }
#'
#' @param x (`ComboSimulations`)\cr the object we want to plot from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the type of plots you want to obtain.
#' @param ... not used.
#'
#' @return A single `ggplot` object if a single panel is produced, otherwise
#'   a `gtable` object.
#'
#' @aliases plot-ComboSimulations-missing
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "ComboSimulations",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c("trajectory", "dosesTried", "trajectory2D"),
    ...
  ) {
    # Validate arguments.
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)

    # Start the plot list.
    plot_list <- list()
    plot_index <- 0L

    # Collect observed doses per drug across simulated trials.
    sim_doses_drug1 <- lapply(x@data, function(d) d@x[, 1L])
    sim_doses_drug2 <- lapply(x@data, function(d) d@x[, 2L])
    dose_grid_drug1 <- x@data[[1L]]@doseGrid[[1L]]
    dose_grid_drug2 <- x@data[[1L]]@doseGrid[[2L]]

    # Summary of trajectories for each drug.
    if ("trajectory" %in% type) {
      max_patients <- max(c(
        sapply(sim_doses_drug1, length),
        sapply(sim_doses_drug2, length)
      ))

      plot_list[[plot_index <- plot_index + 1L]] <-
        h_plot_simulation_trajectory(
          sim_doses = sim_doses_drug1,
          dose_grid = dose_grid_drug1,
          max_patients = max_patients,
          has_placebo = FALSE,
          axis_ticks = "regular"
        ) +
        ggplot2::ggtitle("Trajectory (Drug 1)")

      plot_list[[plot_index <- plot_index + 1L]] <-
        h_plot_simulation_trajectory(
          sim_doses = sim_doses_drug2,
          dose_grid = dose_grid_drug2,
          max_patients = max_patients,
          has_placebo = FALSE,
          axis_ticks = "regular"
        ) +
        ggplot2::ggtitle("Trajectory (Drug 2)")
    }

    # Average dose distributions by drug.
    if ("dosesTried" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_plot_doses_tried(
          sim_doses = sim_doses_drug1,
          dose_grid = dose_grid_drug1
        ) +
        ggplot2::ggtitle("Doses Tried (Drug 1)")

      plot_list[[plot_index <- plot_index + 1L]] <-
        h_plot_doses_tried(
          sim_doses = sim_doses_drug2,
          dose_grid = dose_grid_drug2
        ) +
        ggplot2::ggtitle("Doses Tried (Drug 2)")
    }

    # 2D combination-plane evolution across simulations.
    if ("trajectory2D" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_plot_combo_evolution(sim_data = x@data)
    }

    # Return plot(s).
    if (identical(length(plot_list), 1L)) {
      plot_list[[1L]]
    } else {
      do.call(gridExtra::arrangeGrob, c(plot_list, ncol = 2L))
    }
  }
)

# plot-DualSimulations ----

#' Plot `DualSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' This plot method can be applied to [`DualSimulations`] objects in order to
#' summarize them graphically. In addition to the standard plot types, there is:
#' \describe{
#'   \item{sigma2W}{Plot a boxplot of the final biomarker variance estimates in
#'     the simulated trials}
#'   \item{rho}{Plot a boxplot of the final correlation estimates in the
#'     simulated trials}
#' }
#'
#' @param x (`DualSimulations`)\cr the object we want to plot from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the type of plots you want to obtain.
#'   `"trialsurvival"` is not implemented yet for this class.
#' @param prob_plot_type (`string`)\cr for the doses tried plot, use a
#'   `"lollipop"` (default) or `"bar"` geometry.
#' @param dose_scale (`string`)\cr for dose axes, use `"auto"` (default),
#'   `"linear"`, or `"log"`. See the [`GeneralSimulations`] plot method for
#'   automatic scaling details.
#' @param axis_ticks (`string`)\cr place dose-axis ticks at each dose-grid value
#'   (`"dosegrid"`, the default) or at regular positions selected by `ggplot2`
#'   (`"regular"`). This controls the trajectory y-axis and doses tried x-axis.
#' @param ... additional arguments without method dispatch.
#'
#' @return A single `ggplot` object if a single plot is asked for,
#'   otherwise a `gtable` object.
#'
#' @aliases plot-DualSimulations-missing
#' @example examples/Simulations-method-plot-DualSimulations.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "DualSimulations",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c("trajectory", "dosesTried", "sigma2W", "rho"),
    prob_plot_type = c("lollipop", "bar"),
    dose_scale = c("auto", "linear", "log"),
    axis_ticks = c("dosegrid", "regular"),
    ...
  ) {
    # Validate arguments.
    if ("trialsurvival" %in% type) {
      stop(
        "Plot type 'trialsurvival' is not implemented yet for DualSimulations."
      )
    }
    type <- match.arg(type, several.ok = TRUE)
    prob_plot_type <- match.arg(prob_plot_type)
    dose_scale <- match.arg(dose_scale)
    axis_ticks <- match.arg(axis_ticks)
    assert_character(type, min.len = 1)

    # Start the plot list.
    plot_list <- list()
    plot_index <- 0L

    # Subtract the specific plot types for dual-endpoint simulation results.
    type_reduced <- setdiff(type, c("sigma2W", "rho"))

    # Are there more plots from general?
    more_from_general <- (length(type_reduced) > 0)

    # If so, then produce these plots.
    if (more_from_general) {
      gen_plot <- callNextMethod(
        x = x,
        y = y,
        type = type_reduced,
        prob_plot_type = prob_plot_type,
        dose_scale = dose_scale,
        axis_ticks = axis_ticks
      )
    }

    # Now to the specific dual-endpoint plots.

    # Biomarker variance estimates boxplot.
    if ("sigma2W" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        ggplot(
          data = data.frame(y = x@sigma2w_est),
          aes(x = factor(0), y = y)
        ) +
        geom_boxplot() +
        coord_flip() +
        scale_x_discrete(breaks = NULL) +
        xlab("") +
        ylab("Biomarker variance estimates")
    }

    # Correlation estimates boxplot.
    if ("rho" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        ggplot(
          data = data.frame(y = x@rho_est),
          aes(x = factor(0), y = y)
        ) +
        geom_boxplot() +
        coord_flip() +
        scale_x_discrete(breaks = NULL) +
        xlab("") +
        ylab("Correlation estimates")
    }

    # Return plot(s).
    if (identical(length(plot_list), 0L)) {
      gen_plot
    } else if (identical(length(plot_list), 1L)) {
      if (more_from_general) {
        gridExtra::arrangeGrob(gen_plot, plot_list[[1L]])
      } else {
        plot_list[[1L]]
      }
    } else {
      ret <- do.call(gridExtra::arrangeGrob, plot_list)
      if (more_from_general) {
        gridExtra::arrangeGrob(gen_plot, ret)
      } else {
        ret
      }
    }
  }
)

# summary-GeneralSimulations ----

#' Summarize the `GeneralSimulations`, Relative to a Given Truth
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize simulations relative to a given true dose-toxicity curve.
#'
#' @param object (`GeneralSimulations`)\cr the object we want to summarize.
#' @param truth (`function`)\cr a function which takes as input a dose (vector)
#'   and returns the true probability (vector) for toxicity. Defaults to the
#'   stored simulation truth; supply explicitly for older objects.
#' @param target (`numeric`)\cr the target toxicity interval (default: 20-35%)
#'   (including both bounds) or a single target toxicity rate. For a single
#'   rate, the true MTD is the
#'   highest active dose on the dose grid with true toxicity at or below the target;
#'   if no dose qualifies, there is no true MTD. Selection success is the
#'   proportion of all trials selecting that dose within numerical tolerance,
#'   or making no recommendation
#'   when all active doses exceed the target. Placebo is excluded for both target types.
#' @param ... additional arguments can be supplied here for `truth`.
#'
#' @return An object of class [`GeneralSimulationsSummary`].
#'
#' @aliases summary-GeneralSimulations
#' @export
#'
setMethod(
  f = "summary",
  signature = signature(object = "GeneralSimulations"),
  def = function(
    object,
    truth = get_simulation_truth(object),
    target = c(0.2, 0.35),
    ...
  ) {
    # Validate arguments.
    assert_function(truth)
    assert_numeric(target, min.len = 1, max.len = 2, lower = 0, upper = 1)
    if (length(target) == 2) {
      assert_true(target[1] < target[2])
    }

    # Extract dose grid.
    dose_grid <- object@data[[1]]@doseGrid

    # Evaluate true toxicity at dose grid.
    true_tox <- truth(dose_grid, ...)

    # Identify the true MTD(s) on the dose grid. An interval can contain several
    # target doses, whereas a scalar target uses the highest dose at or below it.
    active <- seq_along(dose_grid) > as.integer(object@data[[1]]@placebo)
    true_mtd <- h_true_mtd(dose_grid[active], true_tox[active], target)

    # Find dose interval corresponding to target tox interval.
    target_dose_interval <- sapply(
      target,
      function(t) {
        # We have to be careful because it might be that in the range of the
        # dose grid, no doses can be found that match the target interval
        # boundaries! In that case we want to return NA.
        r <- try(
          uniroot(
            f = function(x) {
              truth(x, ...) - t
            },
            interval = range(dose_grid)
          )$root,
          silent = TRUE
        )
        if (inherits(r, "try-error")) {
          NA_real_
        } else {
          r
        }
      }
    )

    # What are the levels above target interval?
    x_above_target <- which(true_tox > max(target))

    # Proportion of DLTs in a trial.
    if (object@data[[1]]@placebo) {
      prop_dlts <- vapply(
        object@data,
        function(d) {
          group <- factor(
            d@xLevel == 1L,
            levels = c(FALSE, TRUE),
            labels = c("ACTV", "PLCB")
          )
          tapply(d@y, group, mean)
        },
        c(ACTV = 0, PLCB = 0)
      )
    } else {
      prop_dlts <- sapply(
        object@data,
        function(d) {
          mean(d@y)
        }
      )
    }

    # Mean toxicity risk.
    if (object@data[[1]]@placebo) {
      mean_tox_risk <- sapply(
        object@data,
        function(d) {
          mean(true_tox[d@xLevel[d@xLevel != 1]])
        }
      )
    } else {
      mean_tox_risk <- sapply(
        object@data,
        function(d) {
          mean(true_tox[d@xLevel])
        }
      )
    }

    # Doses selected for MTD.
    dose_selected <- object@doses

    # Replace NA by 0.
    dose_selected[is.na(dose_selected)] <- 0

    # Dose most often selected as MTD.
    dose_most_selected <- as.numeric(names(which.max(table(dose_selected))))
    x_most_selected <- match_within_tolerance(
      dose_most_selected,
      table = dose_grid
    )

    # Observed toxicity rate at dose most often selected.
    # Note: this does not seem very useful!
    # Reason: In case of a fine grid, few patients if any will have been
    # treated at this dose.
    tmp <- sapply(
      object@data,
      function(d) {
        which_at_this_dose <- which(d@x == dose_most_selected)
        n_at_this_dose <- length(which_at_this_dose)
        n_dlt_at_this_dose <- sum(d@y[which_at_this_dose])
        c(
          nAtThisDose = n_at_this_dose,
          nDLTatThisDose = n_dlt_at_this_dose
        )
      }
    )

    obs_tox_rate_at_dose_most_selected <-
      mean(tmp["nDLTatThisDose", ]) / mean(tmp["nAtThisDose", ])

    # Number of patients overall.
    if (object@data[[1]]@placebo) {
      n_obs <- sapply(
        object@data,
        function(x) {
          data.frame(
            n.ACTV = sum(x@xLevel != 1L),
            n.PLCB = sum(x@xLevel == 1L)
          )
        }
      )
      n_obs <- matrix(unlist(n_obs), dim(n_obs))
    } else {
      n_obs <- sapply(
        object@data,
        slot,
        "nObs"
      )
    }

    # Number of patients treated above target tox interval.
    n_above_target <- sapply(
      object@data,
      function(d) {
        sum(d@xLevel %in% x_above_target)
      }
    )

    # Proportion of trials selecting target MTD.
    tox_at_doses <- truth(dose_selected, ...)
    prop_at_target <- if (length(target) == 1L) {
      if (length(true_mtd)) {
        mean(!is.na(match_within_tolerance(object@doses, true_mtd)))
      } else {
        mean(is.na(object@doses))
      }
    } else {
      recommended <- !is.na(object@doses)
      if (object@data[[1]]@placebo) {
        recommended <- recommended &
          is.na(match_within_tolerance(dose_selected, dose_grid[1L]))
      }
      mean(recommended & h_in_range(tox_at_doses, target))
    }

    # Any backfilled? First check if the slot is available.
    any_backfilled <- methods::.hasSlot(object@data[[1]], "backfilled")

    # Number of backfill patients.
    n_backfill <- if (any_backfilled) {
      sapply(
        object@data,
        function(d) {
          sum(d@backfilled)
        }
      )
    } else {
      NULL
    }
    if (!is.null(n_backfill)) {
      any_backfilled <- any(n_backfill > 0)
    }

    # Doses for backfill patients.
    backfill_doses <- if (any_backfilled) {
      lapply(
        object@data,
        function(d) {
          d@x[d@backfilled]
        }
      )
    } else {
      list()
    }

    # Give back an object of class GeneralSimulationsSummary.
    .GeneralSimulationsSummary(
      target = target,
      target_dose_interval = target_dose_interval,
      true_mtd = true_mtd,
      nsim = length(object@data),
      prop_dlts = prop_dlts,
      mean_tox_risk = mean_tox_risk,
      dose_selected = dose_selected,
      dose_most_selected = dose_most_selected,
      obs_tox_rate_at_dose_most_selected = obs_tox_rate_at_dose_most_selected,
      n_obs = n_obs,
      n_above_target = n_above_target,
      tox_at_doses_selected = tox_at_doses,
      prop_at_target = prop_at_target,
      dose_grid = dose_grid,
      placebo = object@data[[1]]@placebo,
      any_backfilled = any_backfilled,
      n_backfill = if (any_backfilled) n_backfill else NULL,
      backfill_doses = backfill_doses
    )
  }
)

# summary-ComboSimulations ----

#' Helper for Evaluating the True Toxicity Probability at a Dose Combination
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Evaluates the true toxicity probability at a given dose combination using the
#' provided `truth` function. The `truth` function can be flexible in how it
#' accepts the dose combination as input, and this helper tries different ways to
#' call it in order to extract the toxicity probability.
#'
#' @param truth (`function`)\cr optional function mapping a dose combination to
#'   a toxicity probability. It can accept one argument (length-2 numeric vector
#'   or one-row matrix) or two numeric arguments (`drug1`, `drug2`).
#' @param dose_pair (`numeric`)\cr a length-2 numeric vector representing the dose
#'  combination for drug1 and drug2.
#' @param ... additional arguments passed to `truth`.
#'
#' @return A numeric value representing the true toxicity probability at the given dose
#'   combination, or `NA_real_` if it cannot be evaluated.
h_eval_combo_truth <- function(truth, dose_pair, ...) {
  # Try truth as function(dose_pair).
  val <- try(truth(dose_pair, ...), silent = TRUE)
  if (!inherits(val, "try-error") && is.numeric(val) && length(val) >= 1L) {
    return(as.numeric(val[1L]))
  }

  # Try truth as function(drug1, drug2).
  val <- try(truth(dose_pair[1L], dose_pair[2L], ...), silent = TRUE)
  if (!inherits(val, "try-error") && is.numeric(val) && length(val) >= 1L) {
    return(as.numeric(val[1L]))
  }

  # Try truth with one-row matrix.
  dose_mat <- matrix(dose_pair, nrow = 1L)
  colnames(dose_mat) <- c("drug1", "drug2")
  val <- try(truth(dose_mat, ...), silent = TRUE)
  if (!inherits(val, "try-error") && is.numeric(val) && length(val) >= 1L) {
    return(as.numeric(val[1L]))
  }

  NA_real_
}


#' Summarize `ComboSimulations`
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Summarize two-drug combination simulations.
#'
#' @param object (`ComboSimulations`)
#'   the object we want to summarize.
#' @param truth (`function`)
#'   function mapping a dose combination to a toxicity probability. Defaults to
#'   the stored simulation truth; supply explicitly for older objects.
#'   It can accept one argument (length-2 numeric vector or one-row matrix) or
#'   two numeric arguments (`drug1`, `drug2`).
#' @param target (`numeric`)
#'   inclusive target toxicity interval or an upper limit that includes the
#'   supplied rate. Trials without a recommendation do not count as selecting
#'   a combination in target.
#' @param ... additional arguments can be supplied here for `truth`.
#'
#' @return An object of class [`ComboSimulationsSummary`].
#'
#' @aliases summary-ComboSimulations
#' @export
setMethod(
  f = "summary",
  signature = signature(object = "ComboSimulations"),
  def = function(
    object,
    truth = get_simulation_truth(object),
    target = c(0.2, 0.35),
    ...
  ) {
    assert_function(truth)
    assert_numeric(target, min.len = 1, max.len = 2, lower = 0, upper = 1)
    if (length(target) == 2L) {
      assert_true(target[1L] < target[2L])
    }

    nsim <- length(object@data)

    prop_dlts <- sapply(
      object@data,
      function(d) {
        if (d@nObs == 0L) {
          NA_real_
        } else {
          sum(d@y) / d@nObs
        }
      }
    )

    mean_tox_risk <- sapply(
      object@fit,
      function(f) {
        if (is.data.frame(f) && ("middle" %in% names(f))) {
          mean(f$middle, na.rm = TRUE)
        } else if (is.matrix(f) && ("middle" %in% colnames(f))) {
          mean(f[, "middle"], na.rm = TRUE)
        } else {
          NA_real_
        }
      }
    )

    n_obs <- as.integer(sapply(object@data, slot, "nObs"))
    dose_selected <- object@doses

    # Replace missing recommendations with 0, consistent with GeneralSimulations.
    dose_selected[is.na(dose_selected)] <- 0

    # Most frequently selected dose combination.
    dose_keys <- apply(dose_selected, 1L, paste, collapse = "||")
    most_selected_key <- names(which.max(table(dose_keys)))
    dose_most_selected <- as.numeric(strsplit(most_selected_key, "\\|\\|")[[
      1L
    ]])

    if (length(dose_most_selected) != 2L) {
      dose_most_selected <- c(NA_real_, NA_real_)
    }

    # Observed toxicity rate at dose most often selected.
    obs_tox_rate_at_dose_most_selected <- if (anyNA(dose_most_selected)) {
      NA_real_
    } else {
      obs_at_most_selected <- sapply(
        object@data,
        function(d) {
          at_dose <- (d@x[, 1L] == dose_most_selected[1L]) &
            (d@x[, 2L] == dose_most_selected[2L])
          c(
            nAtThisDose = sum(at_dose),
            nDLTatThisDose = sum(d@y[at_dose])
          )
        }
      )

      n_at <- sum(obs_at_most_selected["nAtThisDose", ])
      if (n_at > 0L) {
        sum(obs_at_most_selected["nDLTatThisDose", ]) / n_at
      } else {
        NA_real_
      }
    }

    tox_at_doses_selected <- apply(
      dose_selected,
      1L,
      function(dose_row) {
        h_eval_combo_truth(
          truth = truth,
          dose_pair = as.numeric(dose_row),
          ...
        )
      }
    )

    within_target <- if (length(target) == 2L) {
      h_in_range(tox_at_doses_selected, target)
    } else {
      tox_at_doses_selected <= target[1L]
    }
    selected <- rowSums(is.na(object@doses)) == 0L
    prop_at_target <- mean(selected & within_target, na.rm = TRUE)

    .ComboSimulationsSummary(
      target = target,
      nsim = as.integer(nsim),
      n_obs = n_obs,
      prop_dlts = prop_dlts,
      mean_tox_risk = mean_tox_risk,
      dose_selected = dose_selected,
      tox_at_doses_selected = tox_at_doses_selected,
      prop_at_target = prop_at_target,
      dose_most_selected = dose_most_selected,
      obs_tox_rate_at_dose_most_selected = obs_tox_rate_at_dose_most_selected,
      dose_grid = object@data[[1L]]@doseGrid,
      stop_report = object@stop_report,
      stop_reasons = object@stop_reasons,
      additional_stats = object@additional_stats
    )
  }
)

# summary-Simulations ----

#' Summarize Model-Based Design Simulations
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize the model-based design simulations, relative to a given truth.
#'
#' @param object (`Simulations`)\cr the object we want to summarize.
#' @param truth (`function`)\cr a function which takes as input a dose (vector)
#'   and returns the true probability (vector) for toxicity. Defaults to the
#'   stored simulation truth; supply explicitly for older objects.
#' @param target (`numeric`)\cr the target toxicity interval (default: 20-35%)
#'   (including both bounds) or a single target toxicity rate. For a single
#'   rate, the true MTD is the
#'   highest active dose on the dose grid with true toxicity at or below the target;
#'   if no dose qualifies, there is no true MTD. Selection success is the
#'   proportion of all trials selecting that dose within numerical tolerance,
#'   or making no recommendation
#'   when all active doses exceed the target. Placebo is excluded for both target types.
#' @param ... additional arguments can be supplied here for `truth`.
#'
#' @return An object of class [`SimulationsSummary`].
#'
#' @aliases summary-Simulations
#' @example examples/Simulations-method-summary.R
#' @export
#'
setMethod(
  f = "summary",
  signature = signature(object = "Simulations"),
  def = function(
    object,
    truth = get_simulation_truth(object),
    target = c(0.2, 0.35),
    ...
  ) {
    # Call the parent method.
    start <- callNextMethod(
      object = object,
      truth = truth,
      target = target,
      ...
    )

    dose_grid <- object@data[[1]]@doseGrid

    # Dose level most often selected as MTD.
    x_most_selected <-
      match_within_tolerance(start@dose_most_selected, table = dose_grid)

    # Fitted toxicity rate at dose most often selected.
    fit_at_dose_most_selected <-
      sapply(
        object@fit,
        function(f) {
          f$middle[x_most_selected]
        }
      )

    # Mean fitted toxicity (average, lower and upper quantiles)
    # at each dose level (this is required for plotting).
    mean_fit_matrix <- sapply(
      object@fit,
      "[[",
      "middle"
    )
    mean_fit <- list(
      truth = truth(dose_grid, ...),
      average = rowMeans(mean_fit_matrix),
      lower = apply(
        mean_fit_matrix,
        1L,
        quantile,
        0.025
      ),
      upper = apply(
        mean_fit_matrix,
        1L,
        quantile,
        0.975
      )
    )

    # Summarize overdose probabilities only where a final dose was recommended.
    has_recommendation <- !is.na(object@doses)
    overdose_prob <- object@overdose_prob[
      has_recommendation & !is.na(object@overdose_prob)
    ]

    # Give back an object of class SimulationsSummary.
    .SimulationsSummary(
      start,
      stop_report = object@stop_report,
      additional_stats = object@additional_stats,
      fit_at_dose_most_selected = fit_at_dose_most_selected,
      overdose_prob = overdose_prob,
      mean_fit = mean_fit
    )
  }
)

# summary-HierarchicalSimulations ----

#' Select an Arm-Specific Argument
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Returns the arm-specific value from a named list, or returns the original
#' value unchanged when a single shared value was supplied.
#'
#' @param arg (`ANY`)\cr either a shared argument or a named list of arguments.
#' @param arm_name (`string`)\cr hierarchical arm name to select.
#'
#' @return The selected arm-specific argument, or `arg` unchanged.
#'
#' @keywords internal
h_hierarchical_get_arm_arg <- function(arg, arm_name) {
  if (is.list(arg) && !is.function(arg)) {
    assert_names(names(arg), must.include = arm_name)
    arg[[arm_name]]
  } else {
    arg
  }
}

#' Bind Hierarchical Stop Reports for One Arm
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Converts the per-simulation list of hierarchical stopping rule results into
#' the arm-level logical matrix expected by existing simulation summary classes.
#'
#' @param stop_report (`list`)\cr per-simulation list of named arm stop reports.
#' @param arm_name (`string`)\cr hierarchical arm name to extract.
#' @param nsim (`count`)\cr number of simulations.
#'
#' @return A logical matrix with one row per simulation.
#'
#' @keywords internal
h_hierarchical_bind_stop_report <- function(stop_report, arm_name, nsim) {
  arm_report <- lapply(stop_report, function(x) x[[arm_name]])

  if (all(vapply(arm_report, is.null, logical(1L)))) {
    return(matrix(
      TRUE,
      nrow = nsim,
      ncol = 1L,
      dimnames = list(NULL, "Historical arm")
    ))
  }

  arm_report <- lapply(arm_report, function(x) {
    if (is.null(x)) {
      stats::setNames(TRUE, "Historical arm")
    } else {
      x
    }
  })
  h_bind_stop_reports(arm_report)
}

#' Extract Arm-Level Simulations from Hierarchical Simulations
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Rebuilds the simulation object for one hierarchical arm, so that summary
#' calculations can delegate to the existing [`Simulations`] or
#' [`ComboSimulations`] methods.
#'
#' @param object (`HierarchicalSimulations`)\cr hierarchical simulation results.
#' @param arm_name (`string`)\cr hierarchical arm name to extract.
#'
#' @return A [`Simulations`] object for a single-agent arm or a
#'   [`ComboSimulations`] object for a combination arm.
#'
#' @examples
#' arm_data <- Data(
#'   x = c(10, 20),
#'   y = c(0L, 1L),
#'   doseGrid = c(10, 20),
#'   ID = 1L:2L,
#'   cohort = 1L:2L
#' )
#' hierarchical_sims <- HierarchicalSimulations(
#'   data = list(HierarchicalData(arm_a = arm_data)),
#'   doses = list(list(arm_a = 20)),
#'   samples = list(HierarchicalSamples(
#'     data = list(alpha0_arm_a = c(-3, -2)),
#'     options = McmcOptions(burnin = 1, step = 1, samples = 2),
#'     arm_samples = list(arm_a = c(alpha0 = "alpha0_arm_a"))
#'   )),
#'   fit = list(list(arm_a = data.frame(
#'     middle = c(0.1, 0.3),
#'     lower = c(0.05, 0.2),
#'     upper = c(0.2, 0.4)
#'   ))),
#'   stop_reasons = list(list(arm_a = "Minimum patients")),
#'   stop_report = list(list(arm_a = c(`Minimum patients` = TRUE))),
#'   additional_stats = list(list(arm_a = list())),
#'   seed = 123L
#' )
#'
#' get_arm_simulations(hierarchical_sims, "arm_a")
#'
#' @export
get_arm_simulations <- function(object, arm_name) {
  stored_truth <- tryCatch(slot(object, "truth"), error = function(e) NULL)
  arm_truth <- if (!is.null(stored_truth)) {
    h_hierarchical_get_arm_arg(stored_truth, arm_name)
  } else {
    NULL
  }
  nsim <- length(object@data)
  arm_data <- lapply(object@data, function(x) x@arms[[arm_name]])
  arm_fit <- lapply(object@fit, function(x) x[[arm_name]])
  arm_stop_reasons <- lapply(object@stop_reasons, function(x) x[[arm_name]])
  arm_stop_report <- h_hierarchical_bind_stop_report(
    stop_report = object@stop_report,
    arm_name = arm_name,
    nsim = nsim
  )
  arm_additional_stats <- lapply(
    object@additional_stats,
    function(x) x[[arm_name]]
  )

  if (is(arm_data[[1L]], "DataCombo")) {
    arm_doses <- t(vapply(
      object@doses,
      function(x) {
        dose <- x[[arm_name]]
        if (is.null(dose) || identical(dose, NA_real_)) {
          c(NA_real_, NA_real_)
        } else {
          as.numeric(dose)
        }
      },
      numeric(2L)
    ))
    colnames(arm_doses) <- arm_data[[1L]]@drugNames

    ComboSimulations(
      data = arm_data,
      doses = arm_doses,
      fit = arm_fit,
      stop_reasons = arm_stop_reasons,
      stop_report = arm_stop_report,
      additional_stats = arm_additional_stats,
      seed = object@seed,
      truth = arm_truth
    )
  } else {
    arm_doses <- vapply(
      object@doses,
      function(x) {
        dose <- x[[arm_name]]
        if (is.null(dose)) {
          NA_real_
        } else {
          as.numeric(dose)
        }
      },
      numeric(1L)
    )

    Simulations(
      data = arm_data,
      doses = arm_doses,
      fit = arm_fit,
      stop_reasons = arm_stop_reasons,
      stop_report = arm_stop_report,
      additional_stats = arm_additional_stats,
      seed = object@seed,
      truth = arm_truth
    )
  }
}

#' Summarize Hierarchical Design Simulations
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Summarize hierarchical simulations by delegating to the corresponding
#' arm-level simulation summary methods.
#'
#' @param object (`HierarchicalSimulations`)\cr the object we want to summarize.
#' @param truth (`function` or named `list` of `function`)\cr true DLT
#'   probability function(s). If a list is supplied, names must match the
#'   hierarchical arms. Defaults to the stored simulation truth.
#' @param target (`numeric` or named `list` of `numeric`)\cr target toxicity
#'   interval(s). If a list is supplied, names must match the hierarchical arms.
#' @param ... additional arguments can be supplied here for `truth`.
#'
#' @return An object of class [`HierarchicalSimulationsSummary`].
#'
#' @aliases summary-HierarchicalSimulations
#' @export
setMethod(
  f = "summary",
  signature = signature(object = "HierarchicalSimulations"),
  def = function(
    object,
    truth = get_simulation_truth(object),
    target = c(0.2, 0.35),
    ...
  ) {
    arm_names <- names(object@data[[1L]]@arms)
    arm_summaries <- stats::setNames(
      vector("list", length(arm_names)),
      arm_names
    )

    for (arm_name in arm_names) {
      arm_simulations <- get_arm_simulations(object, arm_name)
      arm_summaries[[arm_name]] <- summary(
        arm_simulations,
        truth = h_hierarchical_get_arm_arg(truth, arm_name),
        target = h_hierarchical_get_arm_arg(target, arm_name),
        ...
      )
    }

    .HierarchicalSimulationsSummary(
      arms = arm_summaries,
      nsim = as.integer(length(object@data))
    )
  }
)

# summary-DualSimulations ----

#' Summarize Dual-Endpoint Design Simulations
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize the dual-endpoint design simulations, relative to given true
#' dose-toxicity and dose-biomarker curves.
#'
#' @param object (`DualSimulations`)\cr the object we want to summarize.
#' @param trueTox (`function`)\cr a function which takes as input a dose
#'   (vector) and returns the true probability (vector) for toxicity. Defaults
#'   to the stored simulation truth; supply explicitly for older objects.
#' @param trueBiomarker (`function`)\cr a function which takes as input a dose
#'   (vector) and returns the true biomarker level (vector).
#' @param target (`numeric`)\cr the target toxicity interval (default: 20-35%)
#'   used for the computations.
#' @param ... additional arguments can be supplied here for `trueTox` and
#'   `trueBiomarker`.
#'
#' @return An object of class [`DualSimulationsSummary`].
#'
#' @aliases summary-DualSimulations
#' @example examples/Simulations-method-summary-DualSimulations.R
#' @export
#'
setMethod(
  f = "summary",
  signature = signature(object = "DualSimulations"),
  def = function(
    object,
    trueTox = get_simulation_truth(object),
    trueBiomarker,
    target = c(0.2, 0.35),
    ...
  ) {
    # Call the parent method.
    start <- callNextMethod(
      object = object,
      truth = trueTox,
      target = target,
      ...
    )

    dose_grid <- object@data[[1]]@doseGrid

    # Dose level most often selected as MTD.
    x_most_selected <-
      match_within_tolerance(start@dose_most_selected, table = dose_grid)

    # Fitted biomarker level at dose most often selected.
    biomarker_fit_at_dose_most_selected <-
      sapply(
        object@fit_biomarker,
        function(f) {
          f$middleBiomarker[x_most_selected]
        }
      )

    # Mean fitted biomarker curve (average, lower and upper quantiles)
    # at each dose level (this is required for plotting).
    mean_biomarker_fit_matrix <- sapply(
      object@fit_biomarker,
      "[[",
      "middleBiomarker"
    )
    mean_biomarker_fit <- list(
      truth = trueBiomarker(dose_grid, ...),
      average = rowMeans(mean_biomarker_fit_matrix),
      lower = apply(
        mean_biomarker_fit_matrix,
        1L,
        quantile,
        0.025
      ),
      upper = apply(
        mean_biomarker_fit_matrix,
        1L,
        quantile,
        0.975
      )
    )

    # Give back an object of class DualSimulationsSummary.
    .DualSimulationsSummary(
      start,
      biomarker_fit_at_dose_most_selected = biomarker_fit_at_dose_most_selected,
      mean_biomarker_fit = mean_biomarker_fit
    )
  }
)

# Report-class ----

#' @field object The object from which to report
#' @field df the data frame to which columns are sequentially added
#' @field dfNames the names to which strings are sequentially added
Report <-
  setRefClass(
    "Report",
    fields = list(
      object = "ANY",
      df = "data.frame",
      dfNames = "character"
    ),
    methods = list(
      dfSave = function(res, name) {
        df <<- cbind(df, res)
        dfNames <<- c(dfNames, name)
        res
      },
      report = function(
        slotName,
        description,
        percent = TRUE,
        digits = 0,
        quantiles = c(0.1, 0.9),
        subset = NULL,
        doSum = FALSE
      ) {
        vals <- slot(object, name = slotName)
        if (!is.null(subset)) {
          vals <- vals[subset, ]
        }
        if (doSum) {
          vals <- apply(vals, 2, sum)
        }
        if (percent) {
          unit <- " %"
          vals <- vals * 100
        } else {
          unit <- ""
        }

        res <- paste(
          round(
            if (all(is.na(vals))) NA_real_ else mean(vals, na.rm = TRUE),
            digits
          ),
          unit,
          " (",
          paste(
            round(
              quantile(vals, quantiles, na.rm = TRUE),
              digits
            ),
            unit,
            collapse = ", ",
            sep = ""
          ),
          ")",
          sep = ""
        )

        # Print result to the buffer.
        cat(
          description,
          ":",
          "mean",
          dfSave(res, slotName),
          "\n"
        )
      }
    )
  )

# show ----

#' Show `Simulations` Objects
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Display a brief representation of the [GeneralSimulations] object.
#'
#' @param object (`GeneralSimulations`)\cr the object we want to print.
#'
#' @return Invisibly returns the object itself.
#'
#' @aliases show-GeneralSimulations
#' @export
setMethod(
  f = "show",
  signature = signature(object = "GeneralSimulations"),
  def = function(object) {
    cat(paste0(
      "An object of class '",
      class(object),
      "' containing ",
      length(object@data),
      " simulated trials.\n",
      "Please use 'summary()' to obtain more information.\n"
    ))
    invisible(object)
  }
)

# show-ComboSimulations ----

#' Show `ComboSimulations` Objects
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Display a brief representation of the [`ComboSimulations`] object.
#'
#' @param object (`ComboSimulations`)\cr the object we want to print.
#'
#' @return Invisibly returns the object itself.
#'
#' @aliases show-ComboSimulations
#' @export
setMethod(
  f = "show",
  signature = signature(object = "ComboSimulations"),
  def = function(object) {
    cat(paste0(
      "An object of class '",
      class(object),
      "' containing ",
      nrow(object@doses),
      " simulated combination trials.\n",
      "Please use 'summary()' to obtain more information.\n"
    ))
    invisible(object)
  }
)

# show ----

## show-HierarchicalSimulations ----

#' Show `HierarchicalSimulations` Objects
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Display a brief representation of the [`HierarchicalSimulations`] object.
#'
#' @param object (`HierarchicalSimulations`)\cr the object we want to print.
#'
#' @return Invisibly returns the object itself.
#'
#' @aliases show-HierarchicalSimulations
#' @export
setMethod(
  f = "show",
  signature = signature(object = "HierarchicalSimulations"),
  def = function(object) {
    arm_names <- if (length(object@data) > 0L) {
      names(object@data[[1L]]@arms)
    } else if (length(object@doses) > 0L) {
      names(object@doses[[1L]])
    } else {
      character()
    }

    cat(paste0(
      "An object of class 'HierarchicalSimulations' containing ",
      length(object@data),
      " hierarchical simulated trials.\n",
      "Arms (",
      length(arm_names),
      "): ",
      h_show_hierarchical_names(arm_names),
      "\n",
      "Please use 'summary()' to obtain more information.\n"
    ))

    invisible(object)
  }
)

# show-ComboSimulationsSummary ----

#' Show the Summary of Combination Simulations
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Display a summary of combination simulation results.
#'
#' @param object (`ComboSimulationsSummary`)
#'   the object we want to print.
#'
#' @return Invisibly returns a data frame of the results with one row and
#'   appropriate column names.
#'
#' @aliases show-ComboSimulationsSummary
#' @export
setMethod(
  f = "show",
  signature = signature(object = "ComboSimulationsSummary"),
  def = function(object) {
    r <- Report$new(
      object = object,
      df = as.data.frame(matrix(nrow = 1, ncol = 0)),
      dfNames = character()
    )

    cat(
      "Summary of",
      r$dfSave(object@nsim, "nsim"),
      "combination simulations\n\n"
    )

    r$report("n_obs", "Number of patients overall", percent = FALSE)
    r$report("prop_dlts", "Proportions of DLTs in the trials")
    r$report("mean_tox_risk", "Mean toxicity risks from fitted surfaces")

    dose_selected_drug1 <- object@dose_selected[, 1L]
    dose_selected_drug2 <- object@dose_selected[, 2L]

    dose_drug1_summary <- paste0(
      round(mean(dose_selected_drug1), 1),
      " (",
      paste(
        round(quantile(dose_selected_drug1, c(0.1, 0.9), na.rm = TRUE), 1),
        collapse = ", "
      ),
      ")"
    )
    dose_drug2_summary <- paste0(
      round(mean(dose_selected_drug2), 1),
      " (",
      paste(
        round(quantile(dose_selected_drug2, c(0.1, 0.9), na.rm = TRUE), 1),
        collapse = ", "
      ),
      ")"
    )

    cat(
      "Selected dose for drug 1: mean",
      r$dfSave(dose_drug1_summary, "dose_selected_drug1"),
      "\n"
    )
    cat(
      "Selected dose for drug 2: mean",
      r$dfSave(dose_drug2_summary, "dose_selected_drug2"),
      "\n"
    )

    if (length(object@target) > 0L) {
      cat(
        "Target toxicity interval was",
        r$dfSave(paste(round(object@target * 100), collapse = ", "), "target"),
        "%\n"
      )

      r$report(
        "tox_at_doses_selected",
        "True toxicity at selected combinations"
      )

      cat(
        "Proportion of trials selecting target combination:",
        r$dfSave(object@prop_at_target * 100, "prop_at_target"),
        "%\n"
      )
    }

    cat(
      "Most frequently selected combination:",
      r$dfSave(
        paste(round(object@dose_most_selected, 1), collapse = ", "),
        "dose_most_selected"
      ),
      "\n"
    )
    cat(
      "Observed toxicity rate at most selected combination:",
      r$dfSave(
        round(object@obs_tox_rate_at_dose_most_selected * 100, 1),
        "obs_tox_rate_at_dose_most_selected"
      ),
      "%\n"
    )

    stop_pct_to_print <- h_calc_report_label_percentage(object@stop_report)
    if (length(stop_pct_to_print) > 0) {
      cat(
        "Stop reason triggered:\n",
        paste(
          names(stop_pct_to_print),
          ": ",
          round(stop_pct_to_print, 2),
          "%\n"
        )
      )
    }

    names(r$df) <- r$dfNames
    invisible(r$df)
  }
)

# show-HierarchicalSimulationsSummary ----

#' Show the Summary of Hierarchical Simulations
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Display arm-specific hierarchical simulation summaries.
#'
#' @param object (`HierarchicalSimulationsSummary`)\cr the object we want to print.
#'
#' @return Invisibly returns a named list of arm-level summary data frames.
#'
#' @aliases show-HierarchicalSimulationsSummary
#' @export
setMethod(
  f = "show",
  signature = signature(object = "HierarchicalSimulationsSummary"),
  def = function(object) {
    cat("Summary of", object@nsim, "hierarchical simulations\n")

    arm_dfs <- stats::setNames(
      vector("list", length(object@arms)),
      names(object@arms)
    )

    for (arm_name in names(object@arms)) {
      cat("\nArm:", arm_name, "\n")
      arm_dfs[[arm_name]] <- methods::show(object@arms[[arm_name]])
    }

    invisible(arm_dfs)
  }
)

# show-GeneralSimulationsSummary ----

#' Show the Summary of the Simulations
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Display a summary of general simulation results. Means and quantiles exclude
#' missing values, such as undefined true toxicity when no dose was selected.
#'
#' @param object (`GeneralSimulationsSummary`)\cr the object we want to print.
#'
#' @return Invisibly returns a data frame of the results with one row and
#'   appropriate column names.
#'
#' @aliases show-GeneralSimulationsSummary
#' @export
#'
setMethod(
  f = "show",
  signature = signature(object = "GeneralSimulationsSummary"),
  def = function(object) {
    r <- Report$new(
      object = object,
      df = as.data.frame(matrix(
        nrow = 1,
        ncol = 0
      )),
      dfNames = character()
    )

    cat(
      "Summary of",
      r$dfSave(object@nsim, "nsim"),
      "simulations\n\n"
    )

    cat(
      if (length(object@target) == 1L) {
        "Target toxicity rate was"
      } else {
        "Target toxicity interval was"
      },
      r$dfSave(
        paste(round(object@target * 100), collapse = ", "),
        "target"
      ),
      "%\n"
    )
    cat(
      if (length(object@target) == 1L) {
        "Continuous dose corresponding to the target toxicity rate was"
      } else {
        "Target dose interval corresponding to this was"
      },
      r$dfSave(
        paste(round(object@target_dose_interval, 1), collapse = ", "),
        "target_dose_interval"
      ),
      "\n"
    )
    if (length(object@target) == 1L) {
      cat(
        "True MTD on the dose grid:",
        if (length(object@true_mtd)) object@true_mtd else "none",
        "\n"
      )
    }
    cat(
      "Intervals are corresponding to",
      "10 and 90 % quantiles\n\n"
    )

    if (object@placebo) {
      r$report(
        "n_obs",
        "Number of patients on placebo",
        percent = FALSE,
        subset = 2
      )
      r$report(
        "n_obs",
        "Number of patients on active",
        percent = FALSE,
        subset = 1
      )
      r$report(
        "n_obs",
        "Number of patients overall",
        percent = FALSE,
        doSum = TRUE
      )
    } else {
      r$report("n_obs", "Number of patients overall", percent = FALSE)
    }
    r$report(
      "n_above_target",
      if (length(object@target) == 1L) {
        "Number of patients treated above target toxicity rate"
      } else {
        "Number of patients treated above target tox interval"
      },
      percent = FALSE
    )

    if (object@placebo) {
      r$report(
        "prop_dlts",
        "Proportions of DLTs in the trials for patients on placebo",
        subset = 2
      )
      r$report(
        "prop_dlts",
        "Proportions of DLTs in the trials for patients on active",
        subset = 1
      )
    } else {
      r$report(
        "prop_dlts",
        "Proportions of DLTs in the trials"
      )
    }
    r$report(
      "mean_tox_risk",
      "Mean toxicity risks for the patients on active"
    )
    r$report(
      "dose_selected",
      "Doses selected as MTD",
      percent = FALSE,
      digits = 1
    )
    r$report(
      "tox_at_doses_selected",
      "True toxicity at doses selected"
    )
    cat(
      "Proportion of trials selecting target MTD:",
      r$dfSave(
        object@prop_at_target * 100,
        "prop_at_target"
      ),
      "%\n"
    )
    cat(
      "Dose most often selected as MTD:",
      r$dfSave(
        object@dose_most_selected,
        "dose_most_selected"
      ),
      "\n"
    )
    cat(
      "Observed toxicity rate at dose most often selected:",
      r$dfSave(
        round(object@obs_tox_rate_at_dose_most_selected * 100),
        "obs_tox_rate_at_dose_most_selected"
      ),
      "%\n"
    )

    # Backfill information.
    if (object@any_backfilled) {
      r$report(
        "n_backfill",
        "Number of backfill patients",
        percent = FALSE
      )
      back_dose_tab <- prop.table(table(
        unlist(object@backfill_doses)
      ))
      back_doses <- names(back_dose_tab)
      back_dose_percent <- paste0(round(back_dose_tab * 100, 1), "%")
      cat(
        "Doses for backfill patients:",
        toString(paste0(back_doses, ": ", back_dose_percent)),
        "\n"
      )
    }

    # Finally assign names to the df and return it invisibly.
    names(r$df) <- r$dfNames
    invisible(r$df)
  }
)

# show-SimulationsSummary ----

#' Show the Summary of Model-Based Design Simulations
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Display a summary of model-based design simulation results.
#'
#' @param object (`SimulationsSummary`)\cr the object we want to print.
#'
#' @return Invisibly returns a data frame of the results with one row and
#'   appropriate column names.
#'
#' @aliases show-SimulationsSummary
#' @example examples/Simulations-method-show-SimulationsSummary.R
#' @export
#'
setMethod(
  f = "show",
  signature = signature(object = "SimulationsSummary"),
  def = function(object) {
    # Call the parent method.
    df <- callNextMethod(object)
    df_names <- names(df)

    # Start report object.
    r <- Report$new(
      object = object,
      df = df,
      dfNames = df_names
    )

    # Add one reporting line.
    r$report(
      "fit_at_dose_most_selected",
      "Fitted toxicity rate at dose most often selected"
    )

    if (
      length(object@overdose_prob) > 0L && !all(is.na(object@overdose_prob))
    ) {
      r$report(
        "overdose_prob",
        "Overdose probability at selected dose"
      )
    }

    # Report results of additional statistics summary.
    if (length(unlist(object@additional_stats)) > 0) {
      param_names <- h_summarize_add_stats(
        stats_list = object@additional_stats
      )[[1]]
      averages <- h_summarize_add_stats(stats_list = object@additional_stats)[[
        2
      ]]

      for (i in seq_along(param_names)) {
        cat(param_names[i], ":", round(averages[[i]], 2), "\n")
      }
    }

    # Report individual stopping rules with non-NA labels.
    stop_pct_to_print <- h_calc_report_label_percentage(object@stop_report)

    if (length(stop_pct_to_print) > 0) {
      cat(
        "Stop reason triggered:\n",
        paste(
          names(stop_pct_to_print),
          ": ",
          round(stop_pct_to_print, 2),
          "%\n"
        )
      )
    }

    # And return the updated information.
    names(r$df) <- r$dfNames
    invisible(r$df)
  }
)

# show-DualSimulationsSummary ----

#' Show the Summary of Dual-Endpoint Simulations
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Display a summary of dual-endpoint simulation results.
#'
#' @param object (`DualSimulationsSummary`)\cr the object we want to print.
#'
#' @return Invisibly returns a data frame of the results with one row and
#'   appropriate column names.
#'
#' @aliases show-DualSimulationsSummary
#' @example examples/Simulations-method-show-DualSimulationsSummary.R
#' @export
#'
setMethod(
  f = "show",
  signature = signature(object = "DualSimulationsSummary"),
  def = function(object) {
    # Call the parent method.
    df <- callNextMethod(object)
    df_names <- names(df)

    # Start report object.
    r <- Report$new(
      object = object,
      df = df,
      dfNames = df_names
    )

    # Add one reporting line.
    r$report(
      "biomarker_fit_at_dose_most_selected",
      "Fitted biomarker level at dose most often selected",
      percent = FALSE,
      digits = 1
    )

    # And return the updated information.
    names(r$df) <- r$dfNames
    invisible(r$df)
  }
)

# plot-GeneralSimulationsSummary ----

#' Plot `GeneralSimulationsSummary`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Graphical display of the general simulation summary.
#'
#' This plot method can be applied to [`GeneralSimulationsSummary`] objects in
#' order to summarize them graphically.
#'
#' @param x (`GeneralSimulationsSummary`)\cr the object we want to plot from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the types of plots you want to obtain, see details.
#' @param axis_text_angle (`number`)\cr rotation angle for the MTD estimate
#'   x-axis tick labels. Defaults to 45 degrees.
#' @param true_mtd_legend (`flag`)\cr whether to show the legend for true MTD
#'   triangles. Defaults to `TRUE`.
#' @param ... not used.
#'
#' @details
#' The following plot types are available:
#' \describe{
#'   \item{`"nObs"`}{The distribution of the total number of patients in the
#'     simulated trials. For trials with a placebo, only patients assigned to
#'     an active dose are included.}
#'   \item{`"doseSelected"`}{The distribution of the final selected dose (MTD)
#'     across trials. A selected dose of zero indicates that the trial stopped
#'     because all doses in the dose grid appeared too toxic. Red triangles mark
#'     dose-grid levels whose true toxicity is within the target interval, or
#'     the highest dose with true toxicity at or below a single target rate.}
#'   \item{`"propDLTs"`}{The distribution of the percentage of patients with
#'     dose-limiting toxicities (DLTs). For trials with a placebo, this is the
#'     percentage among patients assigned to an active dose.}
#'   \item{`"nAboveTarget"`}{The distribution of the number of patients treated
#'     at doses above the target toxicity interval or single rate, as determined by the `truth`
#'     and `target` arguments supplied to
#'     [`summary,GeneralSimulations-method`].}
#' }
#' Any subset of these plot types can be requested with `type`.
#'
#' @return A single `ggplot` object if a single plot is
#'   asked for, otherwise a `gtable` object.
#'
#' @aliases plot-GeneralSimulationsSummary-missing
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "GeneralSimulationsSummary",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "nObs",
      "doseSelected",
      "propDLTs",
      "nAboveTarget"
    ),
    axis_text_angle = 45,
    true_mtd_legend = TRUE,
    ...
  ) {
    # Validate arguments.
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)
    assert_number(axis_text_angle, finite = TRUE)
    assert_flag(true_mtd_legend)

    # Start the plot list.
    plot_list <- list()
    plot_index <- 0L

    # Distribution of overall sample size.
    if (x@placebo) {
      if ("nObs" %in% type) {
        plot_list[[plot_index <- plot_index + 1L]] <-
          h_barplot_percentages(
            x = x@n_obs[2, ],
            description = "Number of patients on active in total"
          )
      }
    } else {
      if ("nObs" %in% type) {
        plot_list[[plot_index <- plot_index + 1L]] <-
          h_barplot_percentages(
            x = x@n_obs,
            description = "Number of patients in total"
          )
      }
    }

    # Distribution of final MTD estimate.
    if ("doseSelected" %in% type) {
      dose_selected_plot <-
        h_barplot_percentages(
          x = x@dose_selected,
          description = "MTD estimate",
          x_is_discrete = TRUE,
          discrete_levels = sort(unique(c(x@dose_selected, x@true_mtd))),
          axis_text_angle = axis_text_angle
        ) +
        scale_y_continuous(
          limits = c(0, 100),
          breaks = seq(0, 100, 25),
          expand = expansion(mult = c(0, 0.05)),
          oob = function(x, range) x
        )

      if (length(x@true_mtd) > 0L && all(is.finite(x@true_mtd))) {
        selected_percent <- 100 *
          table(x@dose_selected) /
          length(x@dose_selected)
        marker_height <- as.numeric(
          selected_percent[as.character(x@true_mtd)]
        )
        marker_height[is.na(marker_height)] <- 0
        marker_gap <- max(2, 0.05 * max(selected_percent))
        marker_data <- data.frame(
          dose = as.character(x@true_mtd),
          height = marker_height + marker_gap,
          marker = "True MTD"
        )
        dose_selected_plot <- dose_selected_plot +
          geom_point(
            aes(
              x = .data$dose,
              y = .data$height,
              shape = .data$marker
            ),
            data = marker_data,
            size = 1,
            colour = "red",
            fill = "red",
            show.legend = true_mtd_legend
          ) +
          scale_shape_manual(values = c("True MTD" = 25), name = NULL)
      }

      plot_list[[plot_index <- plot_index + 1L]] <- dose_selected_plot
    }

    # Distribution of proportion of DLTs.
    if (x@placebo) {
      if ("propDLTs" %in% type) {
        plot_list[[plot_index <- plot_index + 1L]] <-
          h_histogram_percentages(
            x = x@prop_dlts[1, ] * 100,
            description = "Proportion of DLTs [%] on active"
          )
      }
    } else {
      if ("propDLTs" %in% type) {
        plot_list[[plot_index <- plot_index + 1L]] <-
          h_histogram_percentages(
            x = x@prop_dlts * 100,
            description = "Proportion of DLTs [%]"
          )
      }
    }

    # Distribution of number of patients treated at too much tox.
    if ("nAboveTarget" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@n_above_target,
          description = "Number of patients above target"
        )
    }

    # First combine these small plots.
    if (length(plot_list)) {
      ret <-
        # If there is only one plot.
        if (identical(length(plot_list), 1L)) {
          # Just use that.
          plot_list[[1L]]
        } else {
          # Multiple plots in this case.
          do.call(
            gridExtra::arrangeGrob,
            plot_list
          )
        }
    }

    # Then return.
    ret
  }
)

# plot-ComboSimulationsSummary ----

#' Plot `ComboSimulationsSummary`
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' Graphical display of combination simulation summaries.
#'
#' @param x (`ComboSimulationsSummary`)
#'   the object we want to plot from.
#' @param y (`missing`)
#'   not used.
#' @param type (`character`)
#'   the types of plots you want to obtain.
#' @param ... not used.
#'
#' @return A single `ggplot` object if a single plot is asked for,
#'   otherwise a `gtable` object.
#'
#' @aliases plot-ComboSimulationsSummary-missing
#' @export
setMethod(
  f = "plot",
  signature = signature(
    x = "ComboSimulationsSummary",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c("nObs", "doseSelectedDrug1", "doseSelectedDrug2", "propDLTs"),
    ...
  ) {
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)

    plot_list <- list()
    plot_index <- 0L

    if ("nObs" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@n_obs,
          description = "Number of patients in total"
        )
    }

    if ("doseSelectedDrug1" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@dose_selected[, 1L],
          description = "Selected dose for drug 1",
          x_is_discrete = TRUE
        )
    }

    if ("doseSelectedDrug2" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@dose_selected[, 2L],
          description = "Selected dose for drug 2",
          x_is_discrete = TRUE
        )
    }

    if ("propDLTs" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_histogram_percentages(
          x = x@prop_dlts * 100,
          description = "Proportion of DLTs [%]"
        )
    }

    if (identical(length(plot_list), 1L)) {
      plot_list[[1L]]
    } else {
      do.call(
        gridExtra::arrangeGrob,
        c(plot_list, ncol = 2L)
      )
    }
  }
)

# plot-SimulationsSummary ----

#' Plot Model-Based Design Simulation Summary
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Graphical display of the simulation summary.
#'
#' This plot method can be applied to [`SimulationsSummary`] objects in order
#' to summarize them graphically. Possible `type` of plots at the moment are
#' those listed in [`plot,GeneralSimulationsSummary,missing-method`] plus:
#'
#' \describe{
#'   \item{meanFit}{Plot showing the average fitted dose-toxicity curve across
#'     the trials, together with 95% credible intervals, and comparison with the
#'     assumed truth (as specified by the `truth` argument to
#'     [`summary,Simulations-method`]). The target toxicity range is shown as a
#'     shaded area; a scalar target is shown as a horizontal dotted line.}
#' }
#'
#' You can specify any subset of these in the `type` argument.
#'
#' @param x (`SimulationsSummary`)\cr the object we want to plot from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the types of plots you want to obtain.
#' @param axis_text_angle (`number`)\cr rotation angle for the MTD estimate
#'   x-axis tick labels. Defaults to 45 degrees.
#' @param true_mtd_legend (`flag`)\cr whether to show the legend for true MTD
#'   triangles. Defaults to `TRUE`.
#' @param ... not used.
#'
#' @return A single `ggplot` object if a single plot is
#'   asked for, otherwise a `gtable` object.
#'
#' @aliases plot-SimulationsSummary-missing
#' @example examples/Simulations-method-plot-SimulationsSummary.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "SimulationsSummary",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "nObs",
      "doseSelected",
      "propDLTs",
      "nAboveTarget",
      "meanFit"
    ),
    axis_text_angle = 45,
    true_mtd_legend = TRUE,
    ...
  ) {
    # Validate arguments.
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)
    assert_number(axis_text_angle, finite = TRUE)
    assert_flag(true_mtd_legend)

    # Subtract the specific plot types for model-based designs.
    type_reduced <- setdiff(
      type,
      "meanFit"
    )

    # Are there more plots from general?
    more_from_general <- (length(type_reduced) > 0)

    # If so, then produce these plots.
    if (more_from_general) {
      ret <- callNextMethod(
        x = x,
        y = y,
        type = type_reduced,
        axis_text_angle = axis_text_angle,
        true_mtd_legend = true_mtd_legend && !"meanFit" %in% type
      )
    }

    # Is the meanFit plot requested?
    if ("meanFit" %in% type) {
      target_is_range <- length(x@target) == 2L

      # Which types of lines do we have?
      linetype <- c(
        "True toxicity",
        "Average estimated toxicity",
        "95% interval for estimated toxicity",
        if (!target_is_range) "Target toxicity"
      )

      # Create the data frame, with true tox, average estimated tox, and 95%
      # (lower, upper) estimated tox (in percentage) stacked below each other.
      dat <- data.frame(
        dose = rep(x@dose_grid, 4L),
        group = rep(1:4, each = length(x@dose_grid)),
        linetype = factor(
          rep(linetype[c(1, 2, 3, 3)], each = length(x@dose_grid)),
          levels = linetype
        ),
        lines = unlist(x@mean_fit) * 100
      )

      # Linetypes for the plot.
      lt <- c(
        "True toxicity" = 1,
        "Average estimated toxicity" = 1,
        "95% interval for estimated toxicity" = 2,
        "Target toxicity" = 3
      )

      # Colour for the plot.
      col <- c(
        "True toxicity" = 1,
        "Average estimated toxicity" = 2,
        "95% interval for estimated toxicity" = 2,
        "Target toxicity" = 2
      )

      # Now create and save the plot.
      this_plot <- ggplot()

      if (target_is_range) {
        target_data <- data.frame(
          ymin = x@target[1L] * 100,
          ymax = x@target[2L] * 100,
          target = "Target toxicity range"
        )
        this_plot <- this_plot +
          geom_rect(
            aes(
              xmin = -Inf,
              xmax = Inf,
              ymin = .data$ymin,
              ymax = .data$ymax,
              fill = .data$target
            ),
            data = target_data,
            alpha = 0.15,
            inherit.aes = FALSE
          ) +
          scale_fill_manual(
            values = c("Target toxicity range" = "red"),
            name = NULL,
            guide = guide_legend(order = 1)
          )
      } else {
        target_data <- data.frame(
          target = "Target toxicity",
          yintercept = x@target * 100
        )
        this_plot <- this_plot +
          geom_hline(
            aes(
              yintercept = .data$yintercept,
              linetype = .data$target,
              colour = .data$target
            ),
            data = target_data
          )
      }

      this_plot <- this_plot +
        geom_line(
          aes(
            x = dose,
            y = lines,
            group = group,
            linetype = linetype,
            col = linetype
          ),
          data = dat
        )

      this_plot <- this_plot +
        scale_linetype_manual(values = lt, name = NULL) +
        scale_colour_manual(values = col, name = NULL) +
        guides(
          linetype = guide_legend(order = 2),
          colour = guide_legend(order = 2)
        ) +
        xlab("Dose level") +
        ylab("Probability of DLT [%]")

      if (
        true_mtd_legend &&
          "doseSelected" %in% type &&
          length(x@true_mtd) > 0L
      ) {
        marker_legend_data <- data.frame(
          dose = x@dose_grid[1L],
          lines = 0,
          marker = "True MTD"
        )
        this_plot <- this_plot +
          geom_point(
            aes(
              x = .data$dose,
              y = .data$lines,
              shape = .data$marker
            ),
            data = marker_legend_data,
            colour = "red",
            fill = "red",
            alpha = 0,
            show.legend = TRUE
          ) +
          scale_shape_manual(values = c("True MTD" = 25), name = NULL) +
          guides(
            shape = guide_legend(
              order = 1,
              override.aes = list(alpha = 1, colour = "red", fill = "red")
            )
          )
      }

      # Add this plot to the bottom.
      ret <-
        if (more_from_general) {
          gridExtra::arrangeGrob(ret, this_plot)
        } else {
          this_plot
        }
    }

    # Then finally plot everything.
    ret
  }
)

# plot-DualSimulationsSummary ----

#' Plot Dual-Endpoint Design Simulation Summary
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Graphical display of dual-endpoint simulation summary.
#'
#' This plot method can be applied to [`DualSimulationsSummary`] objects in
#' order to summarize them graphically. Possible `type` of plots at the moment
#' are those listed in [`plot,SimulationsSummary,missing-method`] plus:
#'
#' \describe{
#'   \item{meanBiomarkerFit}{Plot showing the average fitted dose-biomarker
#'     curve across the trials, together with 95% credible intervals, and
#'     comparison with the assumed truth (as specified by the `trueBiomarker`
#'     argument to [`summary,DualSimulations-method`])}
#' }
#'
#' You can specify any subset of these in the `type` argument.
#'
#' @param x (`DualSimulationsSummary`)\cr the object we want to plot from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the types of plots you want to obtain.
#' @param axis_text_angle (`number`)\cr rotation angle for the MTD estimate
#'   x-axis tick labels. Defaults to 45 degrees.
#' @param ... not used.
#'
#' @return A single `ggplot` object if a single plot is
#'   asked for, otherwise a `gtable` object.
#'
#' @aliases plot-DualSimulationsSummary-missing
#' @example examples/Simulations-method-plot-DualSimulationsSummary.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "DualSimulationsSummary",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "nObs",
      "doseSelected",
      "propDLTs",
      "nAboveTarget",
      "meanFit",
      "meanBiomarkerFit"
    ),
    axis_text_angle = 45,
    ...
  ) {
    # Validate arguments.
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)
    assert_number(axis_text_angle, finite = TRUE)

    # Subtract the specific plot types for dual-endpoint designs.
    type_reduced <- setdiff(
      type,
      "meanBiomarkerFit"
    )

    # Are there more plots from general?
    more_from_general <- (length(type_reduced) > 0)

    # If so, then produce these plots.
    if (more_from_general) {
      ret <- callNextMethod(
        x = x,
        y = y,
        type = type_reduced,
        axis_text_angle = axis_text_angle
      )
    }

    # Is the meanBiomarkerFit plot requested?
    if ("meanBiomarkerFit" %in% type) {
      # Which types of lines do we have?
      linetype <- c(
        "True biomarker",
        "Average estimated biomarker",
        "95% interval for estimated biomarker"
      )

      # Create the data frame, with true biomarker, average estimated
      # biomarker, and 95% (lower, upper) estimated biomarker stacked below
      # each other.
      dat <- data.frame(
        dose = rep(x@dose_grid, 4L),
        group = rep(1:4, each = length(x@dose_grid)),
        linetype = factor(
          rep(linetype[c(1, 2, 3, 3)], each = length(x@dose_grid)),
          levels = linetype
        ),
        lines = unlist(x@mean_biomarker_fit)
      )

      # Linetypes for the plot.
      lt <- c(
        "True biomarker" = 1,
        "Average estimated biomarker" = 1,
        "95% interval for estimated biomarker" = 2
      )

      # Colour for the plot.
      col <- c(
        "True biomarker" = 1,
        "Average estimated biomarker" = 2,
        "95% interval for estimated biomarker" = 2
      )

      # Now create and save the plot.
      this_plot <- ggplot() +
        geom_line(
          aes(
            x = dose,
            y = lines,
            group = group,
            linetype = linetype,
            col = linetype
          ),
          data = dat
        )

      this_plot <- this_plot +
        scale_linetype_manual(values = lt) +
        scale_colour_manual(values = col) +
        xlab("Dose level") +
        ylab("Biomarker level")

      # Add this plot to the bottom.
      ret <-
        if (more_from_general) {
          gridExtra::arrangeGrob(ret, this_plot, heights = c(2 / 3, 1 / 3))
        } else {
          this_plot
        }
    }

    # Then finally plot everything.
    ret
  }
)

# h_pseudo_sim_inverse_dose ----

#' Helper Function to Calculate Inverse Dose
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Creates an inverse function to find the dose corresponding to a target
#' probability.
#'
#' @param f (`function`)\cr the truth function mapping dose to probability.
#' @param lower (`number`)\cr lower bound for root finding.
#' @param upper (`number`)\cr upper bound for root finding.
#'
#' @return A function that takes a probability and returns the corresponding
#'   dose.
#'
#' @keywords internal
h_pseudo_sim_inverse_dose <- function(f, lower = -100, upper = 100) {
  function(y) {
    uniroot((function(x) f(x) - y), lower = lower, upper = upper)[1]
  }
}

# h_pseudo_sim_fit_summary ----

#' Helper Function to Calculate Fit Summary
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Calculates fit summary statistics for pseudo simulations.
#'
#' @param fit_list (`list`)\cr list of fit objects from simulations.
#' @param x_most_selected (`integer`)\cr index of dose most often selected.
#' @param dose_grid (`numeric`)\cr dose grid.
#' @param truth (`function`)\cr truth function.
#'
#' @return A list with `fit_at_dose_most_selected` and `mean_fit` components.
#'
#' @keywords internal
h_pseudo_sim_fit_summary <- function(
  fit_list,
  x_most_selected,
  dose_grid,
  truth
) {
  # Find names in the fit list (check if with or without samples).
  fit_names <- sapply(fit_list, names)

  if ("probDLE" %in% fit_names) {
    fit_at_dose_most_selected <- sapply(
      fit_list,
      function(f) {
        f$probDLE[x_most_selected]
      }
    )
    mean_fit_matrix <- sapply(
      fit_list,
      "[[",
      "probDLE"
    )

    mean_fit <- list(
      truth = truth(dose_grid),
      average = rowMeans(mean_fit_matrix)
    )
  } else {
    fit_at_dose_most_selected <-
      sapply(
        fit_list,
        function(f) {
          f$middle[x_most_selected]
        }
      )

    # Mean fitted toxicity (average, lower and upper quantiles) at each dose
    # level (this is required for plotting).
    mean_fit_matrix <- sapply(
      fit_list,
      "[[",
      "middle"
    )
    mean_fit <- list(
      truth = truth(dose_grid),
      average = rowMeans(mean_fit_matrix),
      lower = apply(
        mean_fit_matrix,
        1L,
        quantile,
        0.025
      ),
      upper = apply(
        mean_fit_matrix,
        1L,
        quantile,
        0.975
      )
    )
  }

  list(
    fit_at_dose_most_selected = fit_at_dose_most_selected,
    mean_fit = mean_fit
  )
}

# summary-PseudoSimulations ----

#' Summarize `PseudoSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize the simulations, relative to a given truth.
#'
#' @param object (`PseudoSimulations`)\cr the object we want to summarize.
#' @param truth (`function`)\cr a function which takes as input a dose (vector)
#'   and returns the true probability (vector) for toxicity. Defaults to the
#'   stored simulation truth; supply explicitly for older objects.
#' @param targetEndOfTrial (`number`)\cr the target probability of DLE wanted
#'   to achieve at the end of a trial.
#' @param targetDuringTrial (`number`)\cr the target probability of DLE wanted
#'   to achieve during a trial.
#' @param ... additional arguments can be supplied here for `truth`.
#'
#' @return An object of class [`PseudoSimulationsSummary`].
#'
#' @aliases summary-PseudoSimulations
#' @example examples/Simulations-method-summarySIMsingle.R
#' @export
#'
setMethod(
  f = "summary",
  signature = signature(object = "PseudoSimulations"),
  def = function(
    object,
    truth = get_simulation_truth(object),
    targetEndOfTrial = 0.3,
    targetDuringTrial = 0.35,
    ...
  ) {
    # Validate arguments.
    assert_function(truth)
    assert_number(targetEndOfTrial, lower = 0, upper = 1)
    assert_number(targetDuringTrial, lower = 0, upper = 1)

    # Extract dose grid.
    dose_grid <- object@data[[1]]@doseGrid

    # Evaluate true DLE at dose grid.
    true_dle <- truth(dose_grid)

    # Function to obtain corresponding dose level given target prob.
    td <- h_pseudo_sim_inverse_dose(truth, 0, max(dose_grid))

    # Find the dose corresponding to the target dose during trial.
    target_dose_end_of_trial <- as.numeric(td(targetEndOfTrial))

    # Find the dose corresponding to the target dose end of trial.
    target_dose_during_trial <- as.numeric(td(targetDuringTrial))

    # Find the dose at dose grid corresponding to the above two quantities.
    target_dose_end_of_trial_at_dose_grid <- dose_grid[max(which(
      target_dose_end_of_trial - dose_grid >= 0
    ))]
    target_dose_during_trial_at_dose_grid <- dose_grid[max(which(
      target_dose_during_trial - dose_grid >= 0
    ))]

    # A summary for all TDtargetEndOfTrial dose obtained.
    tdeot_summary <- summary(object@final_td_target_end_of_trial_estimates)

    final_dose_rec_summary <- tdeot_summary

    ratio_tdeot_summary <- summary(object@final_tdeot_ratios)
    final_ratio_summary <- ratio_tdeot_summary

    # A summary for all TDtargetDuringTrial dose obtained.
    tddt_summary <- summary(object@final_td_target_during_trial_estimates)

    # What are the levels above target End of Trial?
    x_above_target_end_of_trial <- which(true_dle > targetEndOfTrial)

    # What are the levels above target During Trial?
    x_above_target_during_trial <- which(true_dle > targetDuringTrial)

    # Proportion of DLEs in this trial.
    prop_dle <- sapply(
      object@data,
      function(d) {
        mean(d@y)
      }
    )

    # Mean toxicity risk.
    mean_tox_risk <- sapply(
      object@data,
      function(d) {
        mean(true_dle[d@xLevel])
      }
    )

    # Doses selected for MTD.
    dose_selected <- object@doses

    # Replace NA by 0.
    dose_selected[is.na(dose_selected)] <- 0

    # Dose most often selected as MTD.
    dose_most_selected <-
      as.numeric(names(which.max(table(dose_selected))))

    x_most_selected <-
      match_within_tolerance(dose_most_selected, table = dose_grid)

    # Observed toxicity rate at dose most often selected.
    # Note: this does not seem very useful!
    # Reason: In case of a fine grid, few patients if any will have been
    # treated at this dose.
    tmp <-
      sapply(
        object@data,
        function(d) {
          which_at_this_dose <- which(d@x == dose_most_selected)
          n_at_this_dose <- length(which_at_this_dose)
          n_dlt_at_this_dose <- sum(d@y[which_at_this_dose])
          c(
            nAtThisDose = n_at_this_dose,
            nDLTatThisDose = n_dlt_at_this_dose
          )
        }
      )

    obs_tox_rate_at_dose_most_selected <-
      mean(tmp["nDLTatThisDose", ]) / mean(tmp["nAtThisDose", ])

    # Number of patients overall.
    n_obs <- sapply(
      object@data,
      slot,
      "nObs"
    )

    # Number of patients treated above target End of trial.
    n_above_target_end_of_trial <- sapply(
      object@data,
      function(d) {
        sum(d@xLevel %in% x_above_target_end_of_trial)
      }
    )

    # Number of patients treated above target During trial.
    n_above_target_during_trial <- sapply(
      object@data,
      function(d) {
        sum(d@xLevel %in% x_above_target_during_trial)
      }
    )

    tox_at_doses <- truth(dose_selected)

    # Proportion of trials selecting target TDEndOfTrial and TDDuringTrial.
    nsim <- length(object@data)

    prop_at_target_end_of_trial <- (length(which(
      object@doses == target_dose_end_of_trial_at_dose_grid
    ))) /
      nsim

    prop_at_target_during_trial <- (length(which(
      object@doses == target_dose_during_trial_at_dose_grid
    ))) /
      nsim

    # Calculate fit summary using helper function.
    fit_summary <- h_pseudo_sim_fit_summary(
      fit_list = object@fit,
      x_most_selected = x_most_selected,
      dose_grid = dose_grid,
      truth = truth
    )

    # Give back an object of class PseudoSimulationsSummary.
    .PseudoSimulationsSummary(
      target_end_of_trial = targetEndOfTrial,
      target_dose_end_of_trial = target_dose_end_of_trial,
      target_during_trial = targetDuringTrial,
      target_dose_during_trial = target_dose_during_trial,
      target_dose_end_of_trial_at_dose_grid = target_dose_end_of_trial_at_dose_grid,
      target_dose_during_trial_at_dose_grid = target_dose_during_trial_at_dose_grid,
      tdeot_summary = tdeot_summary,
      tddt_summary = tddt_summary,
      final_dose_rec_summary = final_dose_rec_summary,
      ratio_tdeot_summary = ratio_tdeot_summary,
      final_ratio_summary = final_ratio_summary,
      nsim = nsim,
      prop_dle = prop_dle,
      mean_tox_risk = mean_tox_risk,
      dose_selected = dose_selected,
      dose_most_selected = dose_most_selected,
      obs_tox_rate_at_dose_most_selected = obs_tox_rate_at_dose_most_selected,
      n_obs = n_obs,
      n_above_target_end_of_trial = n_above_target_end_of_trial,
      n_above_target_during_trial = n_above_target_during_trial,
      tox_at_doses_selected = tox_at_doses,
      prop_at_target_end_of_trial = prop_at_target_end_of_trial,
      prop_at_target_during_trial = prop_at_target_during_trial,
      dose_grid = dose_grid,
      fit_at_dose_most_selected = fit_summary$fit_at_dose_most_selected,
      stop_report = object@stop_report,
      mean_fit = fit_summary$mean_fit
    )
  }
)

# show-PseudoSimulationsSummary ----

#' Show the Summary of `PseudoSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Display a summary of pseudo simulation results.
#'
#' @param object (`PseudoSimulationsSummary`)\cr the object we want to print.
#'
#' @return Invisibly returns a data frame of the results with one row and
#'   appropriate column names.
#'
#' @aliases show-PseudoSimulationsSummary
#' @example examples/Simulations-method-showSIMsingle.R
#' @export
#'
setMethod(
  f = "show",
  signature = signature(object = "PseudoSimulationsSummary"),
  def = function(object) {
    r <- Report$new(
      object = object,
      df = as.data.frame(matrix(
        nrow = 1,
        ncol = 0
      )),
      dfNames = character()
    )
    cat(
      "Summary of",
      r$dfSave(object@nsim, "nsim"),
      "simulations\n\n"
    )

    cat(
      "Target probability of DLE p(DLE) used at the end of a trial was",
      r$dfSave(
        object@target_end_of_trial * 100,
        "target_end_of_trial"
      ),
      "%\n"
    )

    cat(
      "The dose level corresponds to the target p(DLE) used at the end of a trial, TDEOT, was",
      r$dfSave(
        object@target_dose_end_of_trial,
        "target_dose_end_of_trial"
      ),
      "\n"
    )
    cat(
      "TDEOT at dose Grid was",
      r$dfSave(
        object@target_dose_end_of_trial_at_dose_grid,
        "target_dose_end_of_trial_at_dose_grid"
      ),
      "\n"
    )

    cat(
      "Target p(DLE) used during a trial was",
      r$dfSave(
        object@target_during_trial * 100,
        "target_during_trial"
      ),
      "%\n"
    )

    cat(
      "The dose level corresponds to the target p(DLE) used during a trial, TDDT, was",
      r$dfSave(
        object@target_dose_during_trial,
        "target_dose_during_trial"
      ),
      "\n"
    )

    cat(
      "TDDT at dose Grid was",
      r$dfSave(
        object@target_dose_during_trial_at_dose_grid,
        "target_dose_during_trial_at_dose_grid"
      ),
      "\n"
    )

    r$report("n_obs", "Number of patients overall", percent = FALSE)
    r$report(
      "n_above_target_end_of_trial",
      "Number of patients treated above the target p(DLE) used at the end of a trial",
      percent = FALSE
    )

    r$report(
      "n_above_target_during_trial",
      "Number of patients treated above the target p(DLE) used during a trial",
      percent = FALSE
    )

    r$report(
      "prop_dle",
      "Proportions of observed DLT in the trials"
    )
    r$report(
      "mean_tox_risk",
      "Mean toxicity risks for the patients"
    )
    r$report(
      "dose_selected",
      "Doses selected as TDEOT",
      percent = FALSE,
      digits = 1
    )

    r$report(
      "tox_at_doses_selected",
      "True toxicity at TDEOT"
    )

    cat(
      "Proportion of trials selecting the TDEOT:",
      r$dfSave(
        object@prop_at_target_end_of_trial * 100,
        "percentAtTarget"
      ),
      "%\n"
    )

    cat(
      "Proportion of trials selecting the TDDT:",
      r$dfSave(
        object@prop_at_target_during_trial * 100,
        "percentAtTarget"
      ),
      "%\n"
    )

    cat(
      "Dose most often selected as TDEOT:",
      r$dfSave(
        object@dose_most_selected,
        "doseMostSelected"
      ),
      "\n"
    )
    cat(
      "Observed toxicity rate at dose most often selected:",
      r$dfSave(
        round(object@obs_tox_rate_at_dose_most_selected * 100),
        "obsToxRateAtDoseMostSelected"
      ),
      "%\n"
    )
    r$report(
      "fit_at_dose_most_selected",
      "Fitted probabilities of DLE at dose most often selected"
    )

    TDEOTSum <- object@tdeot_summary

    r$dfSave(as.numeric(TDEOTSum[1]), "TDEOTMin")
    r$dfSave(as.numeric(TDEOTSum[2]), "TDEOTlower")
    r$dfSave(as.numeric(TDEOTSum[3]), "TDEOTMedian")
    r$dfSave(as.numeric(TDEOTSum[4]), "TDEOTMean")
    r$dfSave(as.numeric(TDEOTSum[5]), "TDEOTUpper")
    r$dfSave(as.numeric(TDEOTSum[6]), "TDEOTMax")

    cat(
      "The summary table of the final TDEOT across all simulations\n",
      capture.output(TDEOTSum)[1],
      "\n",
      capture.output(TDEOTSum)[2],
      "\n"
    )

    ratioTDEOTSum <- object@ratio_tdeot_summary

    r$dfSave(as.numeric(ratioTDEOTSum[1]), "ratioTDEOTMin")
    r$dfSave(as.numeric(ratioTDEOTSum[2]), "ratioTDEOTlower")
    r$dfSave(as.numeric(ratioTDEOTSum[3]), "ratioTDEOTMedian")
    r$dfSave(as.numeric(ratioTDEOTSum[4]), "ratioTDEOTMean")
    r$dfSave(as.numeric(ratioTDEOTSum[5]), "ratioTDEOTUpper")
    r$dfSave(as.numeric(ratioTDEOTSum[6]), "ratioTDEOTMax")

    cat(
      "The summary table of the final ratios of the TDEOT across all simulations\n",
      capture.output(ratioTDEOTSum)[1],
      "\n",
      capture.output(ratioTDEOTSum)[2],
      "\n"
    )

    TDDTSum <- object@tddt_summary

    r$dfSave(as.numeric(TDDTSum[1]), "TDDTMin")
    r$dfSave(as.numeric(TDDTSum[2]), "TDDTlower")
    r$dfSave(as.numeric(TDDTSum[3]), "TDDTMedian")
    r$dfSave(as.numeric(TDDTSum[4]), "TDDTMean")
    r$dfSave(as.numeric(TDDTSum[5]), "TDDTUpper")
    r$dfSave(as.numeric(TDDTSum[6]), "TDDTMax")

    cat(
      "The summary table of the final TDDT across all simulations\n",
      capture.output(TDDTSum)[1],
      "\n",
      capture.output(TDDTSum)[2],
      "\n"
    )

    final_dose_rec_sum <- object@final_dose_rec_summary

    r$dfSave(as.numeric(final_dose_rec_sum[1]), "FinalDoseRecMin")
    r$dfSave(as.numeric(final_dose_rec_sum[2]), "FinalDoseReclower")
    r$dfSave(as.numeric(final_dose_rec_sum[3]), "FinalDoseRecMedian")
    r$dfSave(as.numeric(final_dose_rec_sum[4]), "FinalDoseRecMean")
    r$dfSave(as.numeric(final_dose_rec_sum[5]), "FinalDoseRecUpper")
    r$dfSave(as.numeric(final_dose_rec_sum[6]), "FinalDoseRecMax")

    cat(
      "The summary table of dose levels, the optimal dose\n to recommend for subsequent study across all simulations\n",
      capture.output(final_dose_rec_sum)[1],
      "\n",
      capture.output(final_dose_rec_sum)[2],
      "\n"
    )

    final_ratio_sum <- object@final_ratio_summary

    r$dfSave(as.numeric(final_ratio_sum[1]), "FinalratioMin")
    r$dfSave(as.numeric(final_ratio_sum[2]), "Finalratiolower")
    r$dfSave(as.numeric(final_ratio_sum[3]), "FinalratioMedian")
    r$dfSave(as.numeric(final_ratio_sum[4]), "FinalratioMean")
    r$dfSave(as.numeric(final_ratio_sum[5]), "FinalratioUpper")
    r$dfSave(as.numeric(final_ratio_sum[6]), "FinalratioMax")

    cat(
      "The summary table of the final ratios of the optimal dose for stopping across
                  all simulations\n",
      capture.output(final_ratio_sum)[1],
      "\n",
      capture.output(final_ratio_sum)[2],
      "\n\n"
    )

    # Report individual stopping rules with non-NA labels.
    stop_pct_to_print <- h_calc_report_label_percentage(object@stop_report)

    if (length(stop_pct_to_print) > 0) {
      cat(
        "Stop reason triggered:\n",
        paste(names(stop_pct_to_print), ": ", stop_pct_to_print, "%\n")
      )
    }

    # Finally assign names to the df and return it invisibly.
    names(r$df) <- r$dfNames
    invisible(r$df)
  }
)

# plot-PseudoSimulationsSummary ----

#' Plot `PseudoSimulationsSummary`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Graphical display of the simulation summary.
#'
#' This plot method can be applied to [`PseudoSimulationsSummary`] objects in
#' order to summarize them graphically. This can be used when only DLE responses
#' are involved in the simulations. This also applied to results with or without
#' samples generated during the simulations.
#'
#' @param x (`PseudoSimulationsSummary`)\cr the object we want to plot from.
#' @param y (`missing`)\cr missing object, not used.
#' @param type (`character`)\cr the types of plots you want to obtain.
#' @param axis_text_angle (`number`)\cr rotation angle for the MTD estimate
#'   x-axis tick labels. Defaults to 45 degrees.
#' @param ... not used.
#'
#' @return A single `ggplot2` object if a single plot is asked for, otherwise a
#'   `gtable` object.
#'
#' @aliases plot-PseudoSimulationsSummary-missing
#' @example examples/Simulations-method-plotSUMsingle.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "PseudoSimulationsSummary",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "nObs",
      "doseSelected",
      "propDLE",
      "nAboveTargetEndOfTrial",
      "meanFit"
    ),
    axis_text_angle = 45,
    ...
  ) {
    # Validate arguments.
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)
    assert_number(axis_text_angle, finite = TRUE)

    # Start the plot list.
    plot_list <- list()
    plot_index <- 0L

    # Distribution of overall sample size.
    if ("nObs" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@n_obs,
          description = "Number of patients in total"
        )
    }

    # Distribution of final MTD estimate.
    if ("doseSelected" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@dose_selected,
          description = "MTD estimate",
          x_is_discrete = TRUE,
          axis_text_angle = axis_text_angle
        )
    }

    # Distribution of proportion of DLTs.
    if ("propDLE" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_histogram_percentages(
          x = x@prop_dle * 100,
          description = "Proportion of DLE [%]"
        )
    }

    # Distribution of number of patients treated at too much tox.
    if ("nAboveTargetEndOfTrial" %in% type) {
      plot_list[[plot_index <- plot_index + 1L]] <-
        h_barplot_percentages(
          x = x@n_above_target_end_of_trial,
          description = "Number of patients above target"
        )
    }

    # First combine these small plots.
    if (length(plot_list)) {
      ret <-
        # If there is only one plot.
        if (identical(length(plot_list), 1L)) {
          # Just use that.
          plot_list[[1L]]
        } else {
          # Multiple plots in this case.
          do.call(
            gridExtra::arrangeGrob,
            plot_list
          )
        }
    }

    # The meanFit plot.
    if ("meanFit" %in% type) {
      # Find if DLE samples are generated in the simulations by checking if
      # the lower limits of the 95% credibility interval are calculated.
      if (!is.null(x@mean_fit$lower)) {
        # Which types of lines do we have?
        linetype <- c(
          "True toxicity",
          "Average estimated toxicity",
          "95% interval for estimated toxicity"
        )

        # Create the data frame, with true tox, average estimated tox, and 95%
        # (lower, upper) estimated tox (in percentage) stacked below each other.
        dat <- data.frame(
          dose = rep(x@dose_grid, 4L),
          group = rep(1:4, each = length(x@dose_grid)),
          linetype = factor(
            rep(linetype[c(1, 2, 3, 3)], each = length(x@dose_grid)),
            levels = linetype
          ),
          lines = unlist(x@mean_fit) * 100
        )

        # Linetypes for the plot.
        lt <- c(
          "True toxicity" = 1,
          "Average estimated toxicity" = 1,
          "95% interval for estimated toxicity" = 2
        )

        # Colour for the plot.
        col <- c(
          "True toxicity" = 1,
          "Average estimated toxicity" = 2,
          "95% interval for estimated toxicity" = 2
        )

        # Now create and save the plot.
        this_plot <- ggplot() +
          geom_line(
            aes(
              x = dose,
              y = lines,
              group = group,
              linetype = linetype,
              col = linetype
            ),
            data = dat
          )

        this_plot <- this_plot +
          scale_linetype_manual(values = lt) +
          scale_colour_manual(values = col) +
          xlab("Dose level") +
          ylab("Probability of DLE [%]")
      } else {
        # Which types of lines do we have?
        linetype <- c(
          "True toxicity",
          "Average estimated toxicity"
        )

        # Create the data frame, with true tox, average estimated tox
        # (in percentage) stacked below each other.
        dat <- data.frame(
          dose = rep(x@dose_grid, 2L),
          group = rep(1:2, each = length(x@dose_grid)),
          linetype = factor(
            rep(linetype[c(1, 2)], each = length(x@dose_grid)),
            levels = linetype
          ),
          lines = unlist(x@mean_fit) * 100
        )

        # Linetypes for the plot.
        lt <- c(
          "True toxicity" = 1,
          "Average estimated toxicity" = 1
        )

        # Colour for the plot.
        col <- c(
          "True toxicity" = 1,
          "Average estimated toxicity" = 2
        )

        # Now create and save the plot.
        this_plot <- ggplot() +
          geom_line(
            aes(
              x = dose,
              y = lines,
              group = group,
              linetype = linetype,
              col = linetype
            ),
            data = dat
          )

        this_plot <- this_plot +
          scale_linetype_manual(values = lt) +
          scale_colour_manual(values = col) +
          xlab("Dose level") +
          ylab("Probability of DLE [%]")
      }

      # Then add this plot at the bottom.
      ret <- if (exists("ret")) {
        gridExtra::arrangeGrob(ret, this_plot)
      } else {
        this_plot
      }
    }
    ret
  }
)

# plot-PseudoDualSimulations ----

#' Plot `PseudoDualSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize the simulations with plots.
#'
#' This plot method can be applied to [`PseudoDualSimulations`] objects in
#' order to summarize them graphically. Possible `type`s of plots at the moment
#' are:
#' \describe{
#'   \item{trajectory}{Summary of the trajectory of the simulated trials}
#'   \item{dosesTried}{Average proportions of the doses tested in patients}
#'   \item{sigma2}{The variance of the efficacy responses}
#' }
#' You can specify one or both of these in the `type` argument.
#'
#' @param x (`PseudoDualSimulations`)\cr the object we want to plot from.
#' @param y (`missing`)\cr missing object, not used.
#' @param type (`character`)\cr the type of plots you want to obtain.
#'   `"trialsurvival"` is not implemented yet for this class.
#' @param prob_plot_type (`string`)\cr for the doses tried plot, use a
#'   `"lollipop"` (default) or `"bar"` geometry.
#' @param dose_scale (`string`)\cr for dose axes, use `"auto"` (default),
#'   `"linear"`, or `"log"`. See the [`GeneralSimulations`] plot method for
#'   automatic scaling details.
#' @param axis_ticks (`string`)\cr place dose-axis ticks at each dose-grid value
#'   (`"dosegrid"`, the default) or at regular positions selected by `ggplot2`
#'   (`"regular"`). This controls the trajectory y-axis and doses tried x-axis.
#' @param ... additional arguments without method dispatch.
#'
#' @return A single `ggplot2` object if a single plot is asked for, otherwise a
#'   `gtable` object.
#'
#' @aliases plot-PseudoDualSimulations-missing
#' @example examples/Simulations-method-plotSIMDual.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "PseudoDualSimulations",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "trajectory",
      "dosesTried",
      "sigma2"
    ),
    prob_plot_type = c("lollipop", "bar"),
    dose_scale = c("auto", "linear", "log"),
    axis_ticks = c("dosegrid", "regular"),
    ...
  ) {
    # Validate arguments.
    if ("trialsurvival" %in% type) {
      stop(
        "Plot type 'trialsurvival' is not implemented yet for PseudoDualSimulations."
      )
    }
    type <- match.arg(type, several.ok = TRUE)
    prob_plot_type <- match.arg(prob_plot_type)
    dose_scale <- match.arg(dose_scale)
    axis_ticks <- match.arg(axis_ticks)
    assert_character(type, min.len = 1)

    # Start the plot list.
    plot_list <- list()
    plot_index <- 0L

    # Subtract the specific plot types for dual-endpoint simulation results.
    type_reduced <- setdiff(
      type,
      "sigma2"
    )

    # Are there more plots from general?
    more_from_general <- (length(type_reduced) > 0)

    # If so, then produce these plots.
    if (more_from_general) {
      gen_plot <- callNextMethod(
        x = x,
        y = y,
        type = type_reduced,
        prob_plot_type = prob_plot_type,
        dose_scale = dose_scale,
        axis_ticks = axis_ticks
      )
    }

    # Now to the specific dual-endpoint plots:
    # Efficacy variance estimates boxplot.
    if ("sigma2" %in% type) {
      # Save the plot.
      plot_list[[plot_index <- plot_index + 1L]] <-
        ggplot(data = data.frame(y = x@sigma2_est), aes(x = factor(0), y = y)) +
        geom_boxplot() +
        coord_flip() +
        scale_x_discrete(breaks = NULL) +
        xlab("") +
        ylab("Efficacy variance estimates")
    }

    # Then finally plot everything.
    if (identical(length(plot_list), 0L)) {
      return(gen_plot)
    } else if (identical(length(plot_list), 1L)) {
      ret <- plot_list[[1L]]
    } else {
      ret <- do.call(
        gridExtra::arrangeGrob,
        plot_list
      )
    }

    if (more_from_general) {
      ret <- gridExtra::arrangeGrob(gen_plot, ret, heights = c(2 / 3, 1 / 3))
    }

    ret
  }
)

# plot-PseudoDualFlexiSimulations ----

#' Plot `PseudoDualFlexiSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summarize the simulations with plots.
#'
#' This plot method can be applied to [`PseudoDualFlexiSimulations`] objects in
#' order to summarize them graphically. Possible `type`s of plots at the moment
#' are:
#'
#' \describe{
#'   \item{trajectory}{Summary of the trajectory of the simulated trials}
#'   \item{dosesTried}{Average proportions of the doses tested in patients}
#'   \item{sigma2}{The variance of the efficacy responses}
#'   \item{sigma2betaW}{The variance of the random walk model}
#' }
#'
#' You can specify one or both of these in the `type` argument.
#'
#' @param x (`PseudoDualFlexiSimulations`)\cr the object we want to plot from.
#' @param y (`missing`)\cr missing object, not used.
#' @param type (`character`)\cr the type of plots you want to obtain.
#'   `"trialsurvival"` is not implemented yet for this class.
#' @param prob_plot_type (`string`)\cr for the doses tried plot, use a
#'   `"lollipop"` (default) or `"bar"` geometry.
#' @param dose_scale (`string`)\cr for dose axes, use `"auto"` (default),
#'   `"linear"`, or `"log"`. See the [`GeneralSimulations`] plot method for
#'   automatic scaling details.
#' @param axis_ticks (`string`)\cr place dose-axis ticks at each dose-grid value
#'   (`"dosegrid"`, the default) or at regular positions selected by `ggplot2`
#'   (`"regular"`). This controls the trajectory y-axis and doses tried x-axis.
#' @param ... additional arguments without method dispatch.
#'
#' @return A single `ggplot2` object if a single plot is asked for, otherwise a
#'   `gtable` object.
#'
#' @aliases plot-PseudoDualFlexiSimulations-missing
#' @example examples/Simulations-method-plotSIMDualFlexi.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "PseudoDualFlexiSimulations",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "trajectory",
      "dosesTried",
      "sigma2",
      "sigma2betaW"
    ),
    prob_plot_type = c("lollipop", "bar"),
    dose_scale = c("auto", "linear", "log"),
    axis_ticks = c("dosegrid", "regular"),
    ...
  ) {
    # Validate arguments.
    if ("trialsurvival" %in% type) {
      stop(
        "Plot type 'trialsurvival' is not implemented yet for PseudoDualFlexiSimulations."
      )
    }
    type <- match.arg(type, several.ok = TRUE)
    prob_plot_type <- match.arg(prob_plot_type)
    dose_scale <- match.arg(dose_scale)
    axis_ticks <- match.arg(axis_ticks)
    assert_character(type, min.len = 1)

    # Start the plot list.
    plot_list <- list()
    plot_index <- 0L

    # Subtract the specific plot types for dual-endpoint simulation results.
    type_reduced <- setdiff(type, "sigma2betaW")

    # Are there more plots from general?
    more_from_general <- (length(type_reduced) > 0)

    # If so, then produce these plots.
    if (more_from_general) {
      gen_plot <- callNextMethod(
        x = x,
        y = y,
        type = type_reduced,
        prob_plot_type = prob_plot_type,
        dose_scale = dose_scale,
        axis_ticks = axis_ticks
      )
    }

    # Now to the specific dual-endpoint plots:
    # Random walk model variance estimates boxplot.
    if ("sigma2betaW" %in% type) {
      # Save the plot.
      plot_list[[plot_index <- plot_index + 1L]] <-
        ggplot(
          data = data.frame(y = x@sigma2_beta_w_est),
          aes(x = factor(0), y = y)
        ) +
        geom_boxplot() +
        coord_flip() +
        scale_x_discrete(breaks = NULL) +
        xlab("") +
        ylab("Random walk model variance estimates")
    }

    # Then finally plot everything.
    if (identical(length(plot_list), 0L)) {
      return(gen_plot)
    } else if (identical(length(plot_list), 1L)) {
      ret <- plot_list[[1L]]
    } else {
      ret <- do.call(
        gridExtra::arrangeGrob,
        plot_list
      )
    }

    if (more_from_general) {
      ret <- gridExtra::arrangeGrob(gen_plot, ret, heights = c(2 / 3, 1 / 3))
    }

    ret
  }
)

# summary-PseudoDualSimulations ----

#' Summarize `PseudoDualSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summary for Pseudo Dual responses simulations, relative to a given pseudo
#' DLE and efficacy model (except the EffFlexi class model).
#'
#' @param object (`PseudoDualSimulations`)\cr the object we want to summarize.
#' @param trueDLE (`function`)\cr a function which takes as input a dose
#'   (vector) and returns the true probability (vector) of DLE. Defaults to the
#'   stored simulation truth; supply explicitly for older objects.
#' @param trueEff (`function`)\cr a function which takes as input a dose
#'   (vector) and returns the mean efficacy value(s) (vector).
#' @param targetEndOfTrial (`number`)\cr the target probability of DLE that are
#'   used at the end of a trial. Default at 0.3.
#' @param targetDuringTrial (`number`)\cr the target probability of DLE that
#'   are used during the trial. Default at 0.35.
#' @param ... additional arguments can be supplied here for `trueDLE` and
#'   `trueEff`.
#'
#' @return An object of class [`PseudoDualSimulationsSummary`].
#'
#' @aliases summary-PseudoDualSimulations
#' @example examples/Simulations-method-summarySIMDual.R
#' @export
#'
setMethod(
  f = "summary",
  signature = signature(object = "PseudoDualSimulations"),
  def = function(
    object,
    trueDLE = get_simulation_truth(object),
    trueEff,
    targetEndOfTrial = 0.3,
    targetDuringTrial = 0.35,
    ...
  ) {
    # Validate arguments.
    assert_function(trueDLE)
    assert_number(targetEndOfTrial, lower = 0, upper = 1)
    assert_number(targetDuringTrial, lower = 0, upper = 1)

    # Call the parent method.
    start <- callNextMethod(
      object = object,
      truth = trueDLE,
      targetEndOfTrial = targetEndOfTrial,
      targetDuringTrial = targetDuringTrial,
      ...
    )
    dose_grid <- object@data[[1]]@doseGrid

    # Dose level most often selected as MTD (TDtargetEnd of Trial).
    x_most_selected <-
      match_within_tolerance(start@dose_most_selected, table = dose_grid)

    # Check if true Eff is a function (check if special case applies).
    is_true_eff_fx <- is.function(trueEff)

    td_target_end_of_trial <- start@target_dose_end_of_trial

    if (is_true_eff_fx) {
      neg_true_gain_fn <- function(dose) {
        -(trueEff(dose)) / (1 + (trueDLE(dose) / (1 - trueDLE(dose))))
      }
      gstar <- optim(exp(1), neg_true_gain_fn, method = "BFGS")$par
      max_gain_value <- -(optim(
        exp(1),
        neg_true_gain_fn,
        method = "BFGS"
      )$value)
      gstar_at_dose_grid <- dose_grid[max(which(gstar - dose_grid >= 0))]
    } else {
      true_gain <- (trueEff) /
        (1 + (trueDLE(dose_grid) / (1 - trueDLE(dose_grid))))
      max_gain_value <- max(true_gain)
      gstar <- dose_grid[which.max(true_gain)]
      gstar_at_dose_grid <- gstar
    }

    # A summary for all final Gstar obtained.
    gstar_summary <- summary(object@final_gstar_estimates)
    ratio_gstar_summary <- summary(object@final_gstar_ratios)

    final_dose_rec_summary <- summary(object@final_optimal_dose)
    final_ratio_summary <- summary(object@final_ratios)

    # Find names in the fit efficacy list (check if with or without samples).
    fit_names <- sapply(object@fit_eff, names)
    if ("ExpEff" %in% fit_names) {
      # Fitted efficacy level at dose most often selected.
      eff_fit_at_dose_most_selected <- sapply(
        object@fit_eff,
        function(f) {
          f$ExpEff[x_most_selected]
        }
      )
      mean_eff_fit_matrix <- sapply(
        object@fit_eff,
        "[[",
        "ExpEff"
      )

      mean_eff_fit <- list(
        truth = trueEff(dose_grid),
        average = rowMeans(mean_eff_fit_matrix)
      )
    } else {
      # Fitted efficacy level at dose most often selected.
      eff_fit_at_dose_most_selected <-
        sapply(
          object@fit_eff,
          function(f) {
            f$middle[x_most_selected]
          }
        )

      # Mean fitted curve (average, lower and upper quantiles) at each dose
      # level (this is required for plotting).
      mean_eff_fit_matrix <- sapply(
        object@fit_eff,
        "[[",
        "middle"
      )

      # Check if special case applies.
      if (is_true_eff_fx) {
        truth_eff <- trueEff(dose_grid)
      } else {
        truth_eff <- trueEff
      }

      mean_eff_fit <- list(
        truth = truth_eff,
        average = rowMeans(mean_eff_fit_matrix),
        lower = apply(
          mean_eff_fit_matrix,
          1L,
          quantile,
          0.025
        ),
        upper = apply(
          mean_eff_fit_matrix,
          1L,
          quantile,
          0.975
        )
      )
    }

    # Give back an object of class PseudoDualSimulationsSummary.
    .PseudoDualSimulationsSummary(
      start,
      target_gstar = gstar,
      target_gstar_at_dose_grid = gstar_at_dose_grid,
      gstar_summary = gstar_summary,
      ratio_gstar_summary = ratio_gstar_summary,
      final_dose_rec_summary = final_dose_rec_summary,
      final_ratio_summary = final_ratio_summary,
      eff_fit_at_dose_most_selected = eff_fit_at_dose_most_selected,
      mean_eff_fit = mean_eff_fit,
      stop_report = object@stop_report
    )
  }
)

# summary-PseudoDualFlexiSimulations ----

#' Summarize `PseudoDualFlexiSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Summary for `PseudoDualFlexiSimulations` given a pseudo DLE model and
#' the flexible efficacy model.
#'
#' @param object (`PseudoDualFlexiSimulations`)\cr the object we want to
#'   summarize.
#' @param trueDLE (`function`)\cr a function which takes as input a dose
#'   (vector) and returns the true probability of DLE (vector). Defaults to the
#'   stored simulation truth; supply explicitly for older objects.
#' @param trueEff (`numeric`)\cr a vector which takes as input the true mean
#'   efficacy values at all dose levels (in order).
#' @param targetEndOfTrial (`number`)\cr the target probability of DLE that are
#'   used at the end of a trial. Default at 0.3.
#' @param targetDuringTrial (`number`)\cr the target probability of DLE that
#'   are used during the trial. Default at 0.35.
#' @param ... additional arguments can be supplied here for `trueDLE` and
#'   `trueEff`.
#'
#' @return An object of class [`PseudoDualSimulationsSummary`].
#'
#' @aliases summary-PseudoDualFlexiSimulations
#' @example examples/Simulations-method-summarySIMDualFlexi.R
#' @export
#'
setMethod(
  f = "summary",
  signature = signature(object = "PseudoDualFlexiSimulations"),
  def = function(
    object,
    trueDLE = get_simulation_truth(object),
    trueEff,
    targetEndOfTrial = 0.3,
    targetDuringTrial = 0.35,
    ...
  ) {
    # Validate arguments.
    assert_function(trueDLE)
    assert_multi_class(trueEff, classes = c("numeric", "function"))
    assert_number(targetEndOfTrial, lower = 0, upper = 1)
    assert_number(targetDuringTrial, lower = 0, upper = 1)

    # Call the parent method.
    start <- callNextMethod(
      object = object,
      trueDLE = trueDLE,
      trueEff = trueEff,
      targetEndOfTrial = targetEndOfTrial,
      targetDuringTrial = targetDuringTrial,
      ...
    )

    # Give back an object of class PseudoDualSimulationsSummary.
    .PseudoDualSimulationsSummary(start)
  }
)

# show-PseudoDualSimulationsSummary ----

#' Show the Summary of `PseudoDualSimulations`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Display a summary of pseudo dual simulation results.
#'
#' @param object (`PseudoDualSimulationsSummary`)\cr the object we want to print.
#'
#' @return Invisibly returns a data frame of the results with one row and
#'  appropriate column names.
#'
#' @aliases show-PseudoDualSimulationsSummary
#' @example examples/Simulations-method-showSIMDual.R
#' @export
#'
setMethod(
  f = "show",
  signature = signature(object = "PseudoDualSimulationsSummary"),
  def = function(object) {
    # Call the parent method.
    df <- callNextMethod(object)
    df_names <- names(df)

    # Start report object.
    r <- Report$new(
      object = object,
      df = df,
      dfNames = df_names
    )

    # Add three reporting lines.
    cat(
      "Target Gstar, the dose which gives the maximum gain value was",
      r$dfSave(
        object@target_gstar,
        "targetGstar"
      ),
      "\n"
    )
    cat(
      "Target Gstar at dose Grid was",
      r$dfSave(
        object@target_gstar_at_dose_grid,
        "targetGstarAtDoseGrid"
      ),
      "\n"
    )

    GstarSum <- object@gstar_summary

    r$dfSave(as.numeric(GstarSum[1]), "GstarMin")
    r$dfSave(as.numeric(GstarSum[2]), "Gstarlower")
    r$dfSave(as.numeric(GstarSum[3]), "GstarMedian")
    r$dfSave(as.numeric(GstarSum[4]), "GstarMean")
    r$dfSave(as.numeric(GstarSum[5]), "GstarUpper")
    r$dfSave(as.numeric(GstarSum[6]), "GstarMax")

    cat(
      "The summary table of the final Gstar across all simulations\n",
      capture.output(GstarSum)[1],
      "\n",
      capture.output(GstarSum)[2],
      "\n"
    )

    ratio_gstar_sum <- object@ratio_gstar_summary

    r$dfSave(as.numeric(ratio_gstar_sum[1]), "ratioGstarMin")
    r$dfSave(as.numeric(ratio_gstar_sum[2]), "ratioGstarlower")
    r$dfSave(as.numeric(ratio_gstar_sum[3]), "ratioGstarMedian")
    r$dfSave(as.numeric(ratio_gstar_sum[4]), "ratioGstarMean")
    r$dfSave(as.numeric(ratio_gstar_sum[5]), "ratioGstarUpper")
    r$dfSave(as.numeric(ratio_gstar_sum[6]), "ratioGstarMax")

    cat(
      "The summary table of the final ratios of the Gstar across all simulations\n",
      capture.output(ratio_gstar_sum)[1],
      "\n",
      capture.output(ratio_gstar_sum)[2],
      "\n"
    )

    final_dose_rec_sum <- object@final_dose_rec_summary

    r$dfSave(as.numeric(final_dose_rec_sum[1]), "FinalDoseRecMin")
    r$dfSave(as.numeric(final_dose_rec_sum[2]), "FinalDoseReclower")
    r$dfSave(as.numeric(final_dose_rec_sum[3]), "FinalDoseRecMedian")
    r$dfSave(as.numeric(final_dose_rec_sum[4]), "FinalDoseRecMean")
    r$dfSave(as.numeric(final_dose_rec_sum[5]), "FinalDoseRecUpper")
    r$dfSave(as.numeric(final_dose_rec_sum[6]), "FinalDoseRecMax")

    cat(
      "The summary table of dose levels, the optimal dose\n to recommend for subsequent study across all simulations\n",
      capture.output(final_dose_rec_sum)[1],
      "\n",
      capture.output(final_dose_rec_sum)[2],
      "\n"
    )

    final_ratio_sum <- object@final_ratio_summary

    r$dfSave(as.numeric(final_ratio_sum[1]), "FinalratioMin")
    r$dfSave(as.numeric(final_ratio_sum[2]), "Finalratiolower")
    r$dfSave(as.numeric(final_ratio_sum[3]), "FinalratioMedian")
    r$dfSave(as.numeric(final_ratio_sum[4]), "FinalratioMean")
    r$dfSave(as.numeric(final_ratio_sum[5]), "FinalratioUpper")
    r$dfSave(as.numeric(final_ratio_sum[6]), "FinalratioMax")

    cat(
      "The summary table of the final ratios of the optimal dose for stopping across
        all simulations\n",
      capture.output(final_ratio_sum)[1],
      "\n",
      capture.output(final_ratio_sum)[2],
      "\n"
    )

    r$report(
      "eff_fit_at_dose_most_selected",
      "Fitted expected efficacy level at dose most often selected",
      percent = FALSE,
      digits = 1
    )

    # Report individual stopping rules with non-NA labels.
    stop_pct_to_print <- h_calc_report_label_percentage(object@stop_report)

    if (length(stop_pct_to_print) > 0) {
      cat(
        "Stop reason triggered:\n",
        paste(names(stop_pct_to_print), ": ", stop_pct_to_print, "%\n")
      )
    }

    # And return the updated information.
    names(r$df) <- r$dfNames
    invisible(r$df)
  }
)

# plot-PseudoDualSimulationsSummary ----

#' Plot `PseudoDualSimulationsSummary`
#'
#' @description `r lifecycle::badge("stable")`
#'
#' Plot the summary of `PseudoDualSimulations`.
#'
#' This plot method can be applied to [`PseudoDualSimulationsSummary`] objects
#' in order to summarize them graphically. Possible `type` of plots at the
#' moment are those listed in [`plot,PseudoSimulationsSummary,missing-method`]
#' plus:
#'
#' \describe{
#'   \item{meanEffFit}{Plot showing the fitted dose-efficacy curve. If no
#'     samples are involved, only the average fitted dose-efficacy curve across
#'     the trials will be plotted. If samples (DLE and efficacy) are involved,
#'     the average fitted dose-efficacy curve across the trials, together with
#'     the 95% credibility interval; and comparison with the assumed truth (as
#'     specified by the `trueEff` argument to
#'     [`summary,PseudoDualSimulations-method`])}
#' }
#'
#' You can specify any subset of these in the `type` argument.
#'
#' @param x (`PseudoDualSimulationsSummary`)\cr the object we want to plot
#'   from.
#' @param y (`missing`)\cr not used.
#' @param type (`character`)\cr the types of plots you want to obtain.
#' @param axis_text_angle (`number`)\cr rotation angle for the MTD estimate
#'   x-axis tick labels. Defaults to 45 degrees.
#' @param ... not used.
#'
#' @return A single `ggplot2` object if a single plot is asked for, otherwise a
#'   `gtable` object.
#'
#' @aliases plot-PseudoDualSimulationsSummary-missing
#' @example examples/Simulations-method-plotSUMDual.R
#' @export
#'
setMethod(
  f = "plot",
  signature = signature(
    x = "PseudoDualSimulationsSummary",
    y = "missing"
  ),
  def = function(
    x,
    y,
    type = c(
      "nObs",
      "doseSelected",
      "propDLE",
      "nAboveTargetEndOfTrial",
      "meanFit",
      "meanEffFit"
    ),
    axis_text_angle = 45,
    ...
  ) {
    # Validate arguments.
    type <- match.arg(type, several.ok = TRUE)
    assert_character(type, min.len = 1)
    assert_number(axis_text_angle, finite = TRUE)

    # Subtract the specific plot types for dual-endpoint designs.
    type_reduced <- setdiff(
      type,
      "meanEffFit"
    )

    # Are there more plots from general?
    more_from_general <- (length(type_reduced) > 0)

    # If so, then produce these plots.
    if (more_from_general) {
      ret <- callNextMethod(
        x = x,
        y = y,
        type = type_reduced,
        axis_text_angle = axis_text_angle
      )
    }

    # Is the meanEffFit plot requested?
    if ("meanEffFit" %in% type) {
      # Find if Eff samples are generated in the simulations by checking if
      # the lower limits of the 95% credibility interval are calculated.
      if (!is.null(x@mean_eff_fit$lower)) {
        # Which types of lines do we have?
        linetype <- c(
          "True Expected Efficacy",
          "Average estimated expected efficacy",
          "95% interval for estimated expected efficacy"
        )

        # Create the data frame, with true expected efficacy, average
        # estimated expected efficacy, and 95% (lower, upper) estimated
        # expected efficacy stacked below each other.
        dat <- data.frame(
          dose = rep(x@dose_grid, 4L),
          group = rep(1:4, each = length(x@dose_grid)),
          linetype = factor(
            rep(linetype[c(1, 2, 3, 3)], each = length(x@dose_grid)),
            levels = linetype
          ),
          lines = unlist(x@mean_eff_fit)
        )

        # Linetypes for the plot.
        lt <- c(
          "True Expected Efficacy" = 1,
          "Average estimated expected efficacy" = 1,
          "95% interval for estimated expected efficacy" = 2
        )

        # Colour for the plot.
        col <- c(
          "True Expected Efficacy" = 1,
          "Average estimated expected efficacy" = 4,
          "95% interval for estimated expected efficacy" = 4
        )

        # Now create and save the plot.
        this_plot <- ggplot() +
          geom_line(
            aes(
              x = dose,
              y = lines,
              group = group,
              linetype = linetype,
              col = linetype
            ),
            data = dat
          )

        this_plot <- this_plot +
          scale_linetype_manual(values = lt) +
          scale_colour_manual(values = col) +
          xlab("Dose level") +
          ylab("Expected Efficacy level")
      } else {
        # Which types of lines do we have?
        linetype <- c(
          "True Expected Efficacy",
          "Average estimated expected efficacy"
        )

        # Create the data frame, with true expected efficacy and average
        # estimated expected efficacy.
        dat <- data.frame(
          dose = rep(x@dose_grid, 2L),
          group = rep(1:2, each = length(x@dose_grid)),
          linetype = factor(
            rep(linetype[c(1, 2)], each = length(x@dose_grid)),
            levels = linetype
          ),
          lines = unlist(x@mean_eff_fit)
        )

        # Linetypes for the plot.
        lt <- c(
          "True Expected Efficacy" = 1,
          "Average estimated expected efficacy" = 1
        )

        # Colour for the plot.
        col <- c(
          "True Expected Efficacy" = 1,
          "Average estimated expected efficacy" = 4
        )

        # Now create and save the plot.
        this_plot <- ggplot() +
          geom_line(
            aes(
              x = dose,
              y = lines,
              group = group,
              linetype = linetype,
              col = linetype
            ),
            data = dat
          )

        this_plot <- this_plot +
          scale_linetype_manual(values = lt) +
          scale_colour_manual(values = col) +
          xlab("Dose level") +
          ylab("Expected Efficacy level")
      }

      # Add this plot to the bottom.
      ret <-
        if (more_from_general) {
          gridExtra::arrangeGrob(ret, this_plot, heights = c(2 / 3, 1 / 3))
        } else {
          this_plot
        }
    }

    # Then finally plot everything.
    ret
  }
)
