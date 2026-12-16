test_that("h_convert_ordinal_samples works correctly", {
  ordinal_data <- .DefaultDataOrdinal()
  ordinal_model <- .DefaultLogisticLogNormalOrdinal()
  options <- McmcOptions(
    burnin = 5,
    step = 2,
    samples = 10,
    rng_kind = "Mersenne-Twister",
    rng_seed = 0
  )
  samples <- mcmc(ordinal_data, ordinal_model, options)

  actual1 <- h_convert_ordinal_samples(samples, 1L)
  expect_class(actual1, "Samples")
  expect_equal(names(actual1@data), c("alpha0", "alpha1"))
  expect_equal(actual1@data$alpha0, samples@data$alpha1)
  expect_equal(actual1@data$alpha1, samples@data$beta)
  expect_identical(actual1@options, samples@options)

  actual2 <- h_convert_ordinal_samples(samples, 2L)
  expect_class(actual2, "Samples")
  expect_equal(names(actual2@data), c("alpha0", "alpha1"))
  expect_equal(actual2@data$alpha0, samples@data$alpha2)
  expect_equal(actual2@data$alpha1, samples@data$beta)
  expect_identical(actual2@options, samples@options)
})

test_that("h_convert_ordinal_samples fails gracefully with bad input", {
  ordinal_data <- .DefaultDataOrdinal()
  ordinal_model <- .DefaultLogisticLogNormalOrdinal()
  options <- McmcOptions(
    burnin = 5,
    step = 2,
    samples = 10,
    rng_kind = "Mersenne-Twister",
    rng_seed = 0
  )
  samples <- mcmc(ordinal_data, ordinal_model, options)

  expect_error(
    h_convert_ordinal_samples(samples, grade = -1L),
    "Assertion on 'grade' failed: Element 1 is not >= 1."
  )
  expect_error(
    h_convert_ordinal_samples(samples, grade = 2.5),
    "Assertion on 'grade' failed: Must be of type 'integer', not 'double'"
  )
  expect_error(
    h_convert_ordinal_samples(samples, grade = 3L),
    paste0(
      "Assertion on 'c\\(paste0\\(\"alpha\", 1:grade\\), \"beta\"\\)' failed: ",
      "Must be a subset of \\{'alpha1','alpha2','beta'\\}, but has additional ",
      "elements \\{'alpha3'\\}."
    )
  )
  expect_error(
    h_convert_ordinal_samples(ordinal_data, grade = 1L),
    "Assertion on 'obj' failed: Must inherit from class 'Samples', but has class 'DataOrdinal'."
  )
})
test_that("sample summaries retain exact intervals for one point", {
  draws <- matrix(c(1, 2, 4, 8), ncol = 1)
  pairs <- rbind(wide = c(0.1, 0.9), narrow = c(0.25, 0.75))
  actual <- h_sample_summary(draws, 10, pairs, median)
  expect_equal(actual$middle, 3)
  expect_equal(actual$wide[[1]], c(lower = 1.3, upper = 6.8))
  expect_equal(actual$narrow[[1]], c(lower = 1.75, upper = 5))
  expect_identical(
    names(h_sample_summary(draws, 10, unname(pairs))),
    c("dose", "middle", "interval1", "interval2")
  )
  expect_error(h_sample_summary(draws, 10, matrix(c(0.9, 0.1), nrow = 1)))
  rownames(pairs) <- c("middle", "narrow")
  expect_error(h_sample_summary(draws, 10, pairs), "Interval row names")
  rownames(pairs) <- c("time", "narrow")
  expect_error(
    h_sample_summary(draws, 10, pairs, point_name = "time"),
    "Interval row names"
  )
  rownames(pairs) <- c("dose", "narrow")
  pem <- h_sample_summary(draws, 10, pairs, point_name = "time")
  expect_equal(pem$time, 10)
  expect_equal(pem$dose[[1]], c(lower = 1.3, upper = 6.8))
})

test_that("interval ribbons for step curves stay constant between knots", {
  draws <- rbind(c(1, 3, 5), c(2, 6, 10), c(4, 9, 20))
  level <- c(0.5, 0.9)
  summary <- h_sample_summary(draws, c(0, 2, 4), h_sample_intervals(level))
  p <- h_sample_plot(summary, level, "ribbon", "green", FALSE, step = TRUE)
  ribbon <- p$layers[[1]]$data
  wide <- ribbon[ribbon$Type == "90% Credible Interval", ]
  expect_equal(wide$x, c(0, 2, 2, 4, 4))
  expect_equal(
    wide$lower,
    rep(vapply(summary[["90% Credible Interval"]], `[[`, 0, 1L), each = 2L)[1:5]
  )
  expect_identical(p$layers[[1]]$aes_params$fill, "green")
  expect_s3_class(p$layers[[2]]$geom, "GeomStep")
  expect_identical(p$scales$get_scales("alpha")$guide, "none")
  expect_doppel("sample-intervals-step-ribbons", p)
  expect_error(h_sample_intervals(c(0.9, 0.9)))
  expect_error(h_sample_intervals(1), "strictly")
  expect_error(h_sample_intervals(0), "strictly")
})

test_that("h_sample_fit evaluates each dose and forwards response arguments", {
  samples <- h_as_samples(list(alpha0 = c(1, 2, 4, 8)))
  response <- function(dose, model, samples, offset) {
    samples@data$alpha0 + model * dose + offset
  }
  actual <- h_sample_fit(
    samples,
    3,
    c(2, 4),
    c(0.25, 0.75),
    median,
    response,
    offset = 5
  )
  expect_equal(
    actual,
    data.frame(
      dose = c(2, 4),
      middle = c(14, 20),
      lower = c(12.75, 18.75),
      upper = c(16, 22)
    )
  )
  single <- h_sample_fit(
    samples,
    3,
    2,
    rbind(iqr = c(0.25, 0.75)),
    mean,
    response,
    offset = 5
  )
  expect_equal(single$middle, 14.75)
  expect_equal(single$iqr[[1]], c(lower = 12.75, upper = 16))
  expect_error(
    h_sample_fit(samples, 3, "bad", c(0.25, 0.75), mean, response),
    "points"
  )
  expect_error(
    h_sample_fit(samples, 3, 2, c(0.25, 0.75), "bad", response),
    "middle"
  )
})

test_that("h_sample_summary rejects malformed intervals", {
  draws <- matrix(1:12, ncol = 3)
  for (bad in list(
    matrix(0.5, ncol = 1),
    matrix(numeric(), ncol = 2),
    matrix(c(NA, 0.9), ncol = 2),
    matrix(c(-0.1, 0.9), ncol = 2)
  )) {
    expect_error(h_sample_summary(draws, 1:3, bad))
  }
  for (labels in list(c("", "narrow"), c(NA, "narrow"), c("same", "same"))) {
    intervals <- rbind(c(0.1, 0.9), c(0.25, 0.75))
    rownames(intervals) <- labels
    expect_error(h_sample_summary(draws, 1:3, intervals), "Interval row names")
  }
  expect_error(h_sample_summary(draws, 1:3, c(0.9, 0.1)))
})

test_that("h_sample_intervals sorts and labels credible probabilities", {
  actual <- h_sample_intervals(c(0.5, 0.95, 0.8))
  expect_equal(
    actual,
    rbind(
      "95% Credible Interval" = c(0.025, 0.975),
      "80% Credible Interval" = c(0.1, 0.9),
      "50% Credible Interval" = c(0.25, 0.75)
    )
  )
  for (bad in list(numeric(), NA_real_, Inf, -0.1, "bad")) {
    expect_error(h_sample_intervals(bad))
  }
})

test_that("h_sample_plot supports many line styles and dose markers", {
  draws <- rbind(c(1, 3, 5), c(2, 6, 10), c(4, 9, 20))
  level <- seq(0.4, 0.9, by = 0.1)
  summary <- h_sample_summary(draws, c(0, 2, 4), h_sample_intervals(level))
  p <- h_sample_plot(
    summary,
    level,
    multiplier = 100,
    colour = "red",
    point_grid = c(0, 4)
  )
  built <- ggplot2::ggplot_build(p)
  expect_length(unique(built$data[[1]]$linetype), 7L)
  expect_setequal(built$data[[2]]$x, c(0, 4))
  expect_equal(p$data$y[p$data$group == "mean"], c(7 / 3, 6, 35 / 3) * 100)
  expect_identical(p$scales$get_scales("linetype")$guide, "legend")
  expect_doppel("sample-intervals-six-line-styles", p)

  short <- h_sample_summary(draws, c(0, 2, 4), h_sample_intervals(0.9))
  hidden <- h_sample_plot(short, 0.9, showLegend = FALSE, step = TRUE)
  expect_s3_class(hidden$layers[[1]]$geom, "GeomStep")
  expect_length(hidden$layers, 1L)
  expect_identical(hidden$scales$get_scales("linetype")$guide, "none")
  expect_error(h_sample_plot(summary, level, style = "bad"), "arg")
  expect_error(h_sample_plot(summary, level, showLegend = "bad"), "showLegend")
})

test_that("h_sample_plot ribbons show only estimate markers", {
  draws <- rbind(c(1, 3, 5), c(2, 6, 10), c(4, 9, 20))
  level <- c(0.5, 0.9)
  summary <- h_sample_summary(draws, c(0, 2, 4), h_sample_intervals(level))
  p <- h_sample_plot(summary, level, "ribbon", point_grid = c(0, 4))
  built <- ggplot2::ggplot_build(p)
  expect_equal(built$data[[3]]$y, c(7 / 3, 35 / 3))
  expect_s3_class(p$scales$get_scales("alpha")$guide, "GuideLegend")
  single <- h_sample_plot(summary[1L, ], level, "ribbon", step = TRUE)
  expect_equal(nrow(single$layers[[1]]$data), 2L)
  expect_silent(ggplot2::ggplot_build(single))
})

test_that("ribbon legend shading matches overlapping intervals", {
  draws <- rbind(c(1, 3, 5), c(2, 6, 10), c(4, 9, 20))
  for (level in list(0.95, c(0.8, 0.95, 0.9))) {
    summary <- h_sample_summary(draws, c(0, 2, 4), h_sample_intervals(level))
    for (colour in c("blue", "forestgreen")) {
      p <- h_sample_plot(summary, level, "ribbon", ribbon_colour = colour)
      built <- ggplot2::ggplot_build(p)
      alphas <- vapply(
        split(built$data[[1L]]$alpha, built$data[[1L]]$group),
        unique,
        numeric(1)
      )
      expected <- 1 - cumprod(1 - alphas)
      expect_equal(
        p$scales$get_scales("alpha")$guide$params$override.aes$alpha,
        unname(expected)
      )

      path <- tempfile(fileext = ".svg")
      vdiffr::write_svg(p, path)
      svg <- readLines(path)
      unlink(path)
      keys <- svg[grepl("<rect.*fill-opacity:", svg)]
      opacity <- as.numeric(sub(".*fill-opacity: ([0-9.]+).*", "\\1", keys))
      expect_length(opacity, length(level))
      # SVG output rounds opacity after converting it to an 8-bit alpha channel.
      expect_true(all(abs(opacity - expected) < 0.01))
    }
  }
})
