#' Convenience function to make barplots of percentages
#'
#' @param x vector of samples
#' @param description xlab string
#' @param xaxisround rounding for xaxis labels (default: 0, i.e. integers will
#' be used)
#' @param x_is_discrete whether the values on the x-axis should be treated as
#'   discrete categories
#' @param discrete_levels (`numeric` or `NULL`) complete ordered set of discrete
#'   x-axis values. Only used when `x_is_discrete` is `TRUE`.
#' @param axis_text_angle (`number`) rotation angle for x-axis tick labels.
#'
#' @return the ggplot2 object
#'
#' @keywords internal
#' @importFrom ggplot2 ggplot geom_histogram aes xlab ylab xlim
h_barplot_percentages <- function(
  x,
  description,
  xaxisround = 0,
  x_is_discrete = FALSE,
  axis_text_angle = 0,
  discrete_levels = NULL
) {
  assert_number(xaxisround, lower = 0)
  assert_character(description, len = 1, any.missing = FALSE)
  assert_numeric(x)
  assert_flag(x_is_discrete)
  assert_numeric(discrete_levels, null.ok = TRUE, any.missing = FALSE)
  assert_number(axis_text_angle, finite = TRUE)

  percentages <- h_report_percentages(x)
  dat <- data.frame(
    x = if (x_is_discrete) {
      factor(
        as.character(percentages$dose),
        levels = if (is.null(discrete_levels)) {
          as.character(percentages$dose)
        } else {
          discrete_levels
        }
      )
    } else {
      percentages$dose
    },
    perc = percentages$percent
  )
  bar_width <- if (x_is_discrete) {
    0.8
  } else if (nrow(dat) > 1L) {
    min(diff(dat$x)) / 2
  } else {
    1
  }

  plot <- ggplot() +
    geom_bar(
      aes(x = x, y = perc),
      data = dat,
      stat = "identity",
      position = "identity",
      width = bar_width
    ) +
    xlab(description) +
    ylab("Percent")

  if (x_is_discrete) {
    plot +
      scale_x_discrete(drop = FALSE) +
      theme(
        axis.text.x = element_text(
          angle = axis_text_angle,
          hjust = ifelse(axis_text_angle == 0, 0.5, 1)
        )
      )
  } else {
    plot +
      scale_x_continuous(
        breaks = round(dat$x, xaxisround)
      )
  }
}


#' Convenience Function to Make Histograms of Percentages
#'
#' Creates a histogram where the height of each bin is the percentage of all
#' observations in that bin.
#'
#' @param x (`numeric`)
#'   vector of samples.
#' @param description (`string`)
#'   x-axis label.
#' @param bins (`count`)
#'   number of histogram bins.
#'
#' @return A `ggplot2` object.
#'
#' @keywords internal
h_histogram_percentages <- function(x, description, bins = 30L) {
  assert_numeric(x, any.missing = FALSE)
  assert_character(description, len = 1L, any.missing = FALSE)
  assert_count(bins, positive = TRUE)

  ggplot(data.frame(x = x), aes(x = x)) +
    geom_histogram(
      aes(y = after_stat(.data$count / sum(.data$count) * 100)),
      bins = bins,
      boundary = 0
    ) +
    xlab(description) +
    ylab("Percent")
}


#' Helper function to calculate percentage of true stopping rules for
#' report label output
#' calculates true column means and converts output into percentages
#' before combining the output with the report label; output is passed
#' to [`show()`] and output with cat to console
#'
#' @param stop_report object from summary method
#' @return named list with label and percentage of rule activation

h_calc_report_label_percentage <- function(stop_report) {
  result <- h_report_stop_reasons(stop_report)
  stats::setNames(result$percent, result$label)
}


#' Helper function to calculate average across iterations for each additional
#' reporting parameter
#' extracts parameter names as specified by user and averaged the values
#' for each specified parameter to [`show()`] and output with cat to console
#'
#' @param stats_list object from simulation with nested parameter values
#' (sublist for each parameter)
#' @return list of parameter names and averaged values for console output

h_summarize_add_stats <- function(stats_list) {
  # Extract the parameter names
  param_names <- names(stats_list[[1]])

  # Calculate the average for each parameter
  averages <- lapply(param_names, function(param) {
    values <- sapply(stats_list, function(x) x[[param]])
    mean(values)
  })

  list(param_names, averages)
}


#' Store the Arguments Used by Simulation Truth
#'
#' @param truth A toxicity function.
#' @param args Argument rows recycled across trials.
#' @param arg_names Names of arguments used by this function.
#' @return The truth function with argument rows attached when supplied.
#' @keywords internal
#' @noRd
h_store_simulation_truth <- function(truth, args, arg_names = names(args)) {
  if (nrow(args) && length(arg_names)) {
    attr(truth, "simulation_truth_args") <- lapply(
      seq_len(nrow(args)),
      function(i) {
        as.list(args[i, , drop = FALSE])[arg_names]
      }
    )
  }
  truth
}

#' Bind Stored Truth Arguments
#'
#' @param truth A stored toxicity function.
#' @param trial Trial index, or NULL to require a common truth.
#' @param nsim Number of simulated trials.
#' @return A function with the corresponding truth arguments bound.
#' @keywords internal
#' @noRd
h_bind_simulation_truth <- function(truth, trial, nsim) {
  rows <- attr(truth, "simulation_truth_args", exact = TRUE)
  if (is.null(rows)) {
    return(truth)
  }
  if (is.null(trial) && length(unique(head(rows, nsim))) > 1L) {
    stop(
      paste(
        "Stored truth arguments vary across trials. Specify 'trial'",
        "in get_simulation_truth(), or supply an explicit common truth to summary()."
      ),
      call. = FALSE
    )
  }
  args <- rows[[if (is.null(trial)) 1L else (trial - 1L) %% length(rows) + 1L]]
  force(truth)
  function(...) do.call(truth, c(list(...), args))
}

#' Retrieve the Truth Stored on a Simulation Object
#'
#' Returns the toxicity truth supplied to `simulate()`, with its simulation
#' arguments bound. For hierarchical simulations, this can be a named list with
#' one function per arm. When the arguments vary across trials, use `trial` to
#' retrieve a particular trial's truth. Default summaries and reporting
#' collections require a common truth across trials. For summaries, you can
#' also supply an explicit common reference curve.
#' Objects without a stored truth, including objects saved with older package
#' versions, cause an error; supply truth explicitly when summarizing these objects.
#'
#' @param object a [`GeneralSimulations`], [`ComboSimulations`], or
#'   [`HierarchicalSimulations`] object.
#' @param trial Optional one-based trial index. By default, all trials must
#'   share the same truth arguments.
#' @return The stored truth function or named list of arm-specific functions.
#' @examples
#' sims <- GeneralSimulations(list(), numeric(), seed = 1L, truth = plogis)
#' get_simulation_truth(sims)(c(0, 1))
#' @export
get_simulation_truth <- function(object, trial = NULL) {
  assert_multi_class(
    object,
    c("GeneralSimulations", "ComboSimulations", "HierarchicalSimulations")
  )
  truth <- tryCatch(slot(object, "truth"), error = function(e) NULL)
  if (is.null(truth)) {
    stop(
      "No truth is stored on this simulation object. Supply the truth explicitly to summary()."
    )
  }
  nsim <- length(object@data)
  if (!is.null(trial)) {
    assert_int(trial, lower = 1L, upper = nsim)
  }
  if (is.list(truth)) {
    lapply(truth, h_bind_simulation_truth, trial = trial, nsim = nsim)
  } else {
    h_bind_simulation_truth(truth, trial, nsim)
  }
}
