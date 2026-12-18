#' Convert a Samples Object from an ordinal Model to the Equivalent Samples Object
#' from a Binary Model
#'
#' @description `r lifecycle::badge("experimental")`
#'
#' A simple helper function that converts a [`Samples`] object from the fit of an
#' ordinal CRM model to that which would have been obtained from fitting a binary
#' CRM model for toxicities of a specified grade to the same observed data.
#'
#' @param obj (`Samples`)\cr the `Samples` object to covert
#' @param grade (`integer`)\cr the toxicity grade for which the equivalent data
#' is required.
#' @return A [`Samples`] object.
#'
#' @export
h_convert_ordinal_samples <- function(obj, grade) {
  # Validate
  assert_integer(grade, len = 1, lower = 1)
  assert_class(obj, "Samples")
  assert_subset(c(paste0("alpha", 1:grade), "beta"), names(obj@data))
  # Execute
  d <- list(
    "alpha0" = obj@data[[paste0("alpha", grade)]],
    "alpha1" = obj@data$beta
  )
  Samples(data = d, options = obj@options)
}

#' Evaluate and summarize a sampled dose-response curve
#'
#' @param object Posterior samples.
#' @param model Dose-response model.
#' @param points Doses at which to evaluate the curve.
#' @param quantiles Quantile pairs passed to [h_sample_summary()].
#' @param middle Central estimate function.
#' @param response Function evaluating the sampled response at a dose.
#' @param ... Arguments passed to the response function.
#' @return A data frame of posterior curve summaries.
#' @keywords internal
h_sample_fit <- function(
  object,
  model,
  points,
  quantiles,
  middle,
  response,
  ...
) {
  assert_numeric(points)
  assert_function(middle)
  draws <- vapply(
    points,
    function(dose) response(dose, model, object, ...),
    numeric(size(object))
  )
  draws <- matrix(draws, nrow = size(object), ncol = length(points))
  h_sample_summary(draws, points, quantiles, middle)
}

#' Summarize posterior draws at curve points
#'
#' @param samples Matrix with draws in rows and curve points in columns.
#' @param points Numeric curve points.
#' @param quantiles A probability pair or a two-column matrix of pairs.
#' @param middle Function computing the central estimate.
#' @param point_name Name of the curve coordinate column.
#' @return A data frame with a coordinate column and posterior summaries.
#' @keywords internal
h_sample_summary <- function(
  samples,
  points,
  quantiles,
  middle = mean,
  point_name = "dose"
) {
  multiple <- is.matrix(quantiles)
  if (multiple) {
    assert_matrix(
      quantiles,
      mode = "numeric",
      ncols = 2L,
      min.rows = 1L,
      any.missing = FALSE
    )
    interval_names <- rownames(quantiles)
    if (is.null(interval_names)) {
      interval_names <- paste0("interval", seq_len(nrow(quantiles)))
    }
    if (
      anyNA(interval_names) ||
        any(!nzchar(interval_names)) ||
        anyDuplicated(interval_names) ||
        any(interval_names %in% c(point_name, "middle"))
    ) {
      stop(
        sprintf(
          "Interval row names must be nonempty, unique, and different from '%s' and 'middle'.",
          point_name
        )
      )
    }
    for (i in seq_len(nrow(quantiles))) {
      assert_probability_range(quantiles[i, ])
    }
    probabilities <- as.vector(t(quantiles))
  } else {
    assert_probability_range(quantiles)
    probabilities <- quantiles
  }
  ## extract middle curve
  middleCurve <- apply(samples, 2L, FUN = middle)

  ## extract quantiles
  quantCurve <- apply(
    samples,
    2L,
    quantile,
    probs = probabilities,
    names = FALSE
  )

  result <- if (multiple) {
    result <- data.frame(dose = points, middle = middleCurve)
    names(result)[1L] <- point_name
    result[interval_names] <- lapply(seq_len(nrow(quantiles)), function(i) {
      rows <- 2L * i - 1:0
      lapply(seq_along(points), function(j) {
        setNames(quantCurve[rows, j], c("lower", "upper"))
      })
    })
    result
  } else {
    data.frame(
      dose = points,
      middle = middleCurve,
      lower = quantCurve[1, ],
      upper = quantCurve[2, ]
    )
  }
  names(result)[1L] <- point_name
  result
}

#' Convert credible levels to named quantile pairs
#'
#' @param level Distinct probabilities strictly between zero and one.
#' @return A named two-column matrix of quantile probabilities.
#' @keywords internal
h_sample_intervals <- function(level) {
  assert_numeric(
    level,
    lower = 0,
    upper = 1,
    any.missing = FALSE,
    min.len = 1,
    unique = TRUE
  )
  if (any(level <= 0 | level >= 1)) {
    stop("'level' must be strictly between zero and one.")
  }
  level <- sort(level, decreasing = TRUE)
  interval_label <- paste0(
    format(100 * level, trim = TRUE, scientific = FALSE),
    "% Credible Interval"
  )

  intervals <- cbind((1 - level) / 2, (1 + level) / 2)
  rownames(intervals) <- interval_label
  intervals
}

#' Draw posterior curve estimates and credible intervals
#'
#' @param plotData Summary returned by [h_sample_summary()].
#' @param level Credible interval probabilities.
#' @param style Interval geometry.
#' @param ribbon_colour Ribbon fill colour.
#' @param showLegend Whether to display legends.
#' @param multiplier Scale factor for the response.
#' @param colour Curve colour.
#' @param point_grid Points at which to draw markers; NULL omits markers.
#' @param step Whether the curve is a step function.
#' @param target Optional target value or increasing pair of values, before scaling.
#' @return A ggplot object.
#' @keywords internal
h_sample_plot <- function(
  plotData,
  level,
  style = c("line", "ribbon"),
  ribbon_colour = "blue",
  showLegend = TRUE,
  multiplier = 1,
  colour = "blue",
  point_grid = NULL,
  step = FALSE,
  target = NULL
) {
  style <- match.arg(style)
  assert_logical(showLegend)
  intervals <- h_sample_intervals(level)
  level <- sort(level, decreasing = TRUE)
  interval_label <- rownames(intervals)
  bounds <- lapply(interval_label, function(label) plotData[[label]])
  interval_data <- do.call(
    rbind,
    lapply(seq_along(level), function(i) {
      data.frame(
        x = plotData$dose,
        lower = vapply(bounds[[i]], `[[`, numeric(1), 1L) * multiplier,
        upper = vapply(bounds[[i]], `[[`, numeric(1), 2L) * multiplier,
        Type = factor(interval_label[i], levels = interval_label)
      )
    })
  )
  gdata <- rbind(
    data.frame(
      x = plotData$dose,
      y = plotData$middle * multiplier,
      group = "mean",
      Type = "Estimate"
    ),
    data.frame(
      x = interval_data$x,
      y = interval_data$lower,
      group = paste0("lower", interval_data$Type),
      Type = interval_data$Type
    ),
    data.frame(
      x = interval_data$x,
      y = interval_data$upper,
      group = paste0("upper", interval_data$Type),
      Type = interval_data$Type
    )
  )
  gdata$Type <- factor(gdata$Type, levels = c("Estimate", interval_label))

  line_geom <- if (step) geom_step else geom_line
  ret <- ggplot(gdata)
  if (style == "line") {
    line_labels <- c(
      "Estimate",
      interval_label,
      if (length(target) == 1L) "Target"
    )
    # The standard five dashed styles are followed by distinct dash patterns.
    n_intervals <- length(level)
    extra <- if (n_intervals > 5L) {
      vapply(
        seq_len(n_intervals - 5L),
        function(i) {
          digits <- ((i - 1L) %/% c(3375, 225, 15, 1)) %% 15 + 1
          paste0(as.character(as.hexmode(digits)), collapse = "")
        },
        character(1)
      )
    } else {
      character()
    }
    ret <- ret +
      line_geom(
        aes(x = x, y = y, group = group, linetype = Type),
        colour = I(colour)
      ) +
      (if (length(point_grid)) {
        geom_point(
          data = gdata[gdata$x %in% point_grid, ],
          aes(x = x, y = y, group = group),
          colour = I(colour)
        )
      }) +
      scale_linetype_manual(
        breaks = line_labels,
        values = setNames(
          c(
            "solid",
            head(
              c("dashed", "dotted", "dotdash", "longdash", "twodash"),
              n_intervals
            ),
            extra,
            if (length(target) == 1L) "solid"
          ),
          line_labels
        ),
        guide = if (showLegend) "legend" else "none"
      )
  } else {
    ribbon_alpha <- seq(0.15, 0.35, length.out = length(level))
    if (step && nrow(plotData) > 1L) {
      interval_data <- do.call(
        rbind,
        lapply(split(interval_data, interval_data$Type), function(d) {
          indices <- rep(seq_len(nrow(d)), each = 2L)[-(2L * nrow(d))]
          out <- d[indices, ]
          out$x <- c(d$x[1L], rep(d$x[-1L], each = 2L))
          out
        })
      )
    }
    ret <- ret +
      geom_ribbon(
        data = interval_data,
        aes(x = x, ymin = lower, ymax = upper, group = Type, alpha = Type),
        fill = ribbon_colour
      ) +
      line_geom(
        data = gdata[gdata$group == "mean", ],
        aes(x = x, y = y, linetype = Type),
        colour = I(colour)
      ) +
      (if (length(point_grid)) {
        geom_point(
          data = gdata[gdata$group == "mean" & gdata$x %in% point_grid, ],
          aes(x = x, y = y),
          colour = I(colour)
        )
      }) +
      scale_linetype_manual(
        name = "Line",
        breaks = c("Estimate", if (length(target)) "Target"),
        values = c(Estimate = "solid", Target = "dashed"),
        guide = if (showLegend) "legend" else "none"
      ) +
      scale_alpha_manual(
        name = "Credible Interval",
        breaks = interval_label,
        labels = sub(" Credible Interval$", "", interval_label),
        values = ribbon_alpha,
        guide = if (showLegend) {
          # Nested ribbons accumulate opacity from widest to narrowest.
          guide_legend(
            override.aes = list(alpha = 1 - cumprod(1 - ribbon_alpha))
          )
        } else {
          "none"
        }
      )
  }
  if (length(target) && (style == "ribbon" || length(target) == 1L)) {
    ret <- ret +
      geom_hline(
        data = data.frame(y = target * multiplier, Type = "Target"),
        aes(yintercept = y, linetype = Type),
        colour = if (style == "ribbon") "black" else "blue"
      )
  } else if (length(target) == 2L) {
    ret <- ret +
      annotate(
        "rect",
        xmin = -Inf,
        xmax = Inf,
        ymin = target[1] * multiplier,
        ymax = target[2] * multiplier,
        fill = "blue",
        alpha = 0.1
      )
  }
  ret
}
