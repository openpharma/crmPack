skip_on_cran_but_not_ci()

# size ----

## Samples ----

test_that("size-Samples returns correct number of samples", {
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))
  samples2 <- h_as_samples(
    list(
      alpha0 = seq(from = 1, length.out = 50),
      alpha1 = seq(from = 60, length.out = 50)
    )
  )
  expect_identical(size(samples), 4L)
  expect_identical(size(samples2), 50L)
})

# names ----

## Samples ----

test_that("names-Samples returns correct names of the parameters", {
  samples <- h_as_samples(list(
    alpha0 = c(0, -1),
    alpha1 = c(2, 1),
    beta = c(4, 7)
  ))
  samples2 <- h_as_samples(
    list(a = matrix(5:8, nrow = 2), z = matrix(1:4, nrow = 2))
  )
  expect_identical(names(samples), c("alpha0", "alpha1", "beta"))
  expect_identical(names(samples2), c("a", "z"))
})

# get ----

## Samples ----

test_that("get-Samples fails gracefully with bad input", {
  samples <- Samples(
    data = list(good = 1:3),
    options = McmcOptions(samples = 3)
  )
  expect_error(
    get(samples, "bad"),
    "Assertion on 'pos' failed: Must be element of set \\{'good'\\}, but is 'bad'."
  )
  expect_error(
    get(samples, c("bad", "worse")),
    "Assertion on 'pos' failed: Must have length 1."
  )

  dualSamples <- Samples(
    data = list(good = matrix(1:6, ncol = 2)),
    options = McmcOptions(samples = 3)
  )
  expect_error(
    get(dualSamples, "good", envir = "NotNumeric"),
    "Assertion on 'envir' failed: Must be of type 'integer', not 'character'."
  )
  expect_error(
    get(dualSamples, "good", envir = pi),
    "Assertion on 'envir' failed: Must be of type 'integer', not 'double'."
  )
  expect_error(
    get(dualSamples, "good", envir = 99L),
    "Assertion on 'envir' failed: Must be a subset of \\{'1','2'\\}, but has additional elements \\{'99'\\}"
  )
})

test_that("get-Samples returns correct values", {
  mcmcOptions <- McmcOptions(samples = 3)
  samples <- Samples(
    data = list(alpha0 = 1:3, alpha1 = 4:6),
    options = mcmcOptions
  )

  for (param in names(samples@data)) {
    expected <- data.frame(
      Iteration = as.integer(1:3),
      Chain = 1L,
      Parameter = as.factor(param),
      value = as.double(samples@data[[param]])
    )

    attr(expected, "description") <- param
    attr(expected, "nBurnin") <- mcmcOptions@burnin
    attr(expected, "nChains") <- 1L
    attr(expected, "nParameters") <- 1L
    attr(expected, "nThin") <- mcmcOptions@step
    attr(expected, "nIterations") <- mcmcOptions@iterations
    attr(expected, "parallel") <- FALSE

    expect_identical(get(samples, param), expected)
  }

  dualData <- DataDual(doseGrid = c(seq(from = 10, to = 80, by = 10)))
  dualModel <- DualEndpointRW(
    mean = c(0, 1),
    cov = matrix(c(1, 0, 0, 1), nrow = 2),
    sigma2betaW = 0.01,
    sigma2W = c(a = 0.1, b = 0.1),
    rho = c(a = 1, b = 1),
    rw1 = TRUE
  )
  mcmcOptions <- McmcOptions(burnin = 5, step = 2, samples = 2)
  set.seed(94)
  dualSamples <- mcmc(dualData, dualModel, mcmcOptions)
  param <- "betaZ"
  actual <- get(dualSamples, param)
  assert_data_frame(actual)
  assert_set_equal(names(actual), c("Iteration", "Chain", "Parameter", "value"))
  expected <- data.frame(
    Iteration = rep(
      1:((mcmcOptions@iterations - mcmcOptions@burnin) / mcmcOptions@step),
      times = ncol(dualSamples@data[[param]])
    ),
    Chain = 1L,
    Parameter = as.factor(
      paste0(
        param,
        "[",
        rep(
          seq_len(ncol(dualSamples@data[[param]])),
          each = (mcmcOptions@iterations - mcmcOptions@burnin) /
            mcmcOptions@step
        ),
        "]"
      )
    ),
    value = matrix(dualSamples@data[[param]], ncol = 1)
  )
  attr(expected, "description") <- paste0(
    param,
    "[",
    seq_len(ncol(dualSamples@data[[param]])),
    "]"
  )
  attr(expected, "nBurnin") <- mcmcOptions@burnin
  attr(expected, "nChains") <- 1L
  attr(expected, "nParameters") <- as.integer(ncol(dualSamples@data[[param]]))
  attr(expected, "nThin") <- mcmcOptions@step
  attr(expected, "nIterations") <- mcmcOptions@iterations
  attr(expected, "parallel") <- FALSE
  expect_identical(actual, expected)
})

# fit ----

## Samples-GeneralModel ----

test_that("general fit calculates multiple intervals in list columns", {
  samples <- h_as_samples(list(alpha0 = c(-2, -1, 0, 1, 2), alpha1 = rep(1, 5)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))
  intervals <- rbind(wide = c(0.025, 0.975), narrow = c(0.1, 0.9))
  result <- fit(samples, model, data, quantiles = intervals)
  expect_named(result, c("dose", "middle", "wide", "narrow"))
  for (name in rownames(intervals)) {
    single <- fit(samples, model, data, quantiles = intervals[name, ])
    expect_named(single, c("dose", "middle", "lower", "upper"))
    expect_equal(result$middle, single$middle)
    expect_equal(
      vapply(result[[name]], `[[`, numeric(1), "lower"),
      single$lower
    )
    expect_equal(
      vapply(result[[name]], `[[`, numeric(1), "upper"),
      single$upper
    )
  }
  single_dose <- fit(samples, model, data, points = 1, quantiles = intervals)
  expect_equal(single_dose$wide[[1]], result$wide[[1]])
  unnamed <- fit(samples, model, data, quantiles = unname(intervals))
  expect_named(unnamed, c("dose", "middle", "interval1", "interval2"))
  one_interval <- fit(
    samples,
    model,
    data,
    quantiles = intervals[1, , drop = FALSE]
  )
  expect_named(one_interval, c("dose", "middle", "wide"))
  expect_equal(one_interval$wide, result$wide)
  expect_error(fit(
    samples,
    model,
    data,
    quantiles = matrix(1, nrow = 1, ncol = 3)
  ))
  expect_error(fit(samples, model, data, quantiles = rbind(c(0, 2), c(0, 1))))
  expect_error(
    fit(samples, model, data, quantiles = rbind(dose = c(0, 1))),
    "row names"
  )
})

test_that("general fit retains numeric-pair results and supports custom intervals", {
  samples <- h_as_samples(list(alpha0 = c(-2, 0, 1, 3), alpha1 = c(1, 1, 1, 1)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))
  points <- c(1, 1.5, 2)
  intervals <- rbind(full = c(0, 1), inner = c(0.25, 0.75))
  multiple <- fit(
    samples,
    model,
    data,
    points = points,
    quantiles = intervals,
    middle = median
  )
  default <- fit(samples, model, data, points = points)
  explicit <- fit(
    samples,
    model,
    data,
    points = points,
    quantiles = c(0.025, 0.975)
  )
  expect_identical(default, explicit)
  expect_named(default, c("dose", "middle", "lower", "upper"))
  expect_equal(multiple$dose, points)
  for (i in seq_along(points)) {
    probabilities <- prob(points[i], model, samples)
    expect_equal(multiple$middle[i], median(probabilities))
    expect_equal(
      unname(multiple$full[[i]]),
      unname(quantile(probabilities, c(0, 1)))
    )
    expect_equal(
      unname(multiple$inner[[i]]),
      unname(quantile(probabilities, c(0.25, 0.75)))
    )
    expect_equal(default$middle[i], mean(probabilities))
    expect_equal(
      c(default$lower[i], default$upper[i]),
      unname(quantile(probabilities, c(0.025, 0.975)))
    )
  }
  expect_error(
    fit(samples, model, data, quantiles = rbind(a = c(0.8, 0.2))),
    "sorted"
  )
  expect_error(
    fit(samples, model, data, quantiles = rbind(a = c(0, 1), a = c(0.1, 0.9))),
    "row names"
  )
})
test_that("fit-Samples fails gracefully with bad inputs", {
  mcmcOptions <- McmcOptions(samples = 3)
  samples <- Samples(
    data = list(alpha0 = 1:3, alpha1 = 4:6),
    options = mcmcOptions
  )
  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )
  emptyData <- Data(doseGrid = seq(10, 80, 10))

  expect_error(
    fit(samples, model, emptyData, quantiles = c(0.025, 99)),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fit(samples, model, emptyData, points = "A"),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
})

test_that("fit-Samples works correctly for tox-only models", {
  checkIt <- function(
    middleFunc = mean,
    lowerQuantile = 0.025,
    upperQuantile = 0.975,
    tolerance = 1e-06,
    seed
  ) {
    mcmcOptions <- McmcOptions()
    sampleCount <- (mcmcOptions@iterations - mcmcOptions@burnin) /
      mcmcOptions@step

    model <- LogisticLogNormal(
      mean = c(-0.85, 1),
      cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
      ref_dose = 56
    )
    emptyData <- Data(doseGrid = seq(10, 80, 10))
    samples <- Samples(
      data = list(
        alpha0 = rnorm(
          sampleCount,
          mean = model@params@mean[1],
          sd = model@params@cov[1, 1]
        ),
        alpha1 = rnorm(
          sampleCount,
          mean = model@params@mean[2],
          sd = model@params@cov[2, 2]
        )
      ),
      mcmcOptions
    )
    actual <- fit(
      samples,
      model,
      emptyData,
      middle = middleFunc,
      quantiles = c(lowerQuantile, upperQuantile)
    )

    expected <- tibble::tibble(
      alpha0 = samples@data$alpha0,
      alpha1 = samples@data$alpha1
    ) %>%
      tidyr::expand(
        tidyr::nesting(alpha0, alpha1),
        dose = emptyData@doseGrid
      ) %>%
      dplyr::mutate(
        Z = exp(alpha0 + alpha1 * log(dose / model@ref_dose)),
        Prob = Z / (1 + Z)
      ) %>%
      dplyr::group_by(dose) %>%
      dplyr::summarise(
        middle = middleFunc(Prob),
        lower = quantile(Prob, probs = lowerQuantile),
        upper = quantile(Prob, probs = upperQuantile),
        .groups = "drop"
      ) %>%
      as.data.frame()

    expect_equal(actual, expected, tolerance = 1e-06)
  }

  checkIt(seed = 123)
  checkIt(seed = 456, middleFunc = median)
  checkIt(seed = 789, lowerQuantile = 0.25, upperQuantile = 0.75)
})

## Samples-LogisticLogNormalGrouped ----

test_that("fit-Samples works specifically also for LogisticLogNormalGrouped", {
  mcmcOptions <- McmcOptions(samples = 3)
  samples <- Samples(
    data = list(
      alpha0 = -1:1,
      delta0 = c(0, 1, -1),
      alpha1 = -1:1,
      delta1 = c(-1, 0, 2)
    ),
    options = mcmcOptions
  )
  model <- .DefaultLogisticLogNormalGrouped()
  emptyData <- Data(doseGrid = seq(10, 80, 10))

  result <- expect_silent(fit(samples, model, emptyData, group = "combo"))
  expect_data_frame(result)
  expect_equal(nrow(result), length(emptyData@doseGrid))
  expect_named(result, c("dose", "middle", "lower", "upper"))
})

test_that("fit-Samples works specifically also for TwoDrugsCombo", {
  model <- h_get_two_drugs_combo()
  data <- h_get_data_combo()
  samples <- h_as_samples(list(
    alpha0 = matrix(
      c(-3.0, -3.5, -2.5, -3.0),
      nrow = 2L,
      byrow = TRUE,
      dimnames = list(NULL, model@drug_names)
    ),
    alpha1 = matrix(
      c(1.0, 1.2, 0.8, 1.1),
      nrow = 2L,
      byrow = TRUE,
      dimnames = list(NULL, model@drug_names)
    ),
    eta = c(0.0, 0.2)
  ))
  # We extra change here the column order and see if still everything works below.
  points <- rbind(
    c(drug2 = 20, drug1 = 10),
    c(drug2 = 40, drug1 = 20)
  )

  actual <- fit(samples, model, data, points = points, middle = mean)

  points <- points[, c(2, 1)]
  log_dose1 <- log(points[, 1] / model@ref_dose[1])
  log_dose2 <- log(points[, 2] / model@ref_dose[2])
  p1 <- plogis(sweep(
    samples@data$alpha1[, 1, drop = FALSE] %*% t(log_dose1),
    1L,
    samples@data$alpha0[, 1],
    "+"
  ))
  p2 <- plogis(sweep(
    samples@data$alpha1[, 2, drop = FALSE] %*% t(log_dose2),
    1L,
    samples@data$alpha0[, 2],
    "+"
  ))
  p0 <- p1 + p2 - p1 * p2
  expected_odds <- (p0 / (1 - p0)) *
    exp(
      samples@data$eta %o%
        apply(sweep(points, 2L, model@ref_dose, "/"), 1L, prod)
    )
  expected_prob <- expected_odds / (1 + expected_odds)
  expected <- data.frame(
    drug1 = points[, 1],
    drug2 = points[, 2],
    middle = apply(expected_prob, 2L, mean),
    lower = apply(expected_prob, 2L, quantile, probs = 0.025),
    upper = apply(expected_prob, 2L, quantile, probs = 0.975)
  )

  expect_equal(actual, expected, tolerance = 1e-7)
})

## Samples-DataModel ----

test_that("fit-Samples works correctly for dual models", {
  # TODO: Check for numerical correctness
  dualData <- DataDual(
    ID = 1L:12L,
    cohort = c(6, 6, 6, 7, 7, 7, 8, 8, 8, 9, 9, 9),
    x = c(10, 10, 10, 20, 20, 20, 40, 40, 40, 50, 50, 50),
    y = c(0, 1, 0, 0, 1, 1, 0, 0, 1, 0, 1, 1),
    w = c(0.7, 0.55, 0.6, 0.52, 0.54, 0.56, 0.43, 0.41, 0.39, 0.34, 0.38, 0.21),
    doseGrid = c(seq(from = 10, to = 80, by = 10))
  )

  model <- DualEndpointRW(
    mean = c(0, 1),
    cov = matrix(c(1, 0, 0, 1), nrow = 2),
    sigma2betaW = 0.01,
    sigma2W = c(a = 0.1, b = 0.1),
    rho = c(a = 1, b = 1),
    rw1 = TRUE
  )

  options <- McmcOptions(rng_kind = "Mersenne-Twister", rng_seed = 1234567)
  samples <- mcmc(dualData, model, options)

  actual <- fit(samples, model, dualData)

  expect_equal(class(actual), "data.frame")
  expect_setequal(
    names(actual),
    c(
      "dose",
      "middle",
      "lower",
      "upper",
      "middleBiomarker",
      "lowerBiomarker",
      "upperBiomarker"
    )
  )
  expect_snap(actual)
  expect_curve_intervals(function(...) fit(samples, model, dualData, ...))
})

## Samples-LogisticLogNormalOrdinal

test_that("fit-Samples-LogisticLogNormalOrdinal works correctly", {
  ordinal_data <- DataOrdinal(
    doseGrid = seq(10, 100, 10),
    x = c(10, 20, 30, 40, 50, 50, 50),
    y = c(0L, 0L, 0L, 0L, 0L, 1L, 2L),
    ID = 1L:7L,
    cohort = as.integer(c(1:4, 5, 5, 5)),
    yCategories = c("No Tox" = 0L, "Sub tox AE" = 1L, "DLT" = 2L)
  )

  ordinal_model <- .DefaultLogisticLogNormalOrdinal()

  mcmc_options <- McmcOptions(
    rng_kind = "Mersenne-Twister",
    rng_seed = 195114
  )

  samples <- mcmc(ordinal_data, ordinal_model, mcmc_options)

  actual1 <- fit(samples, ordinal_model, ordinal_data, grade = 1L)
  expected1 <- data.frame(
    dose = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100),
    middle = c(
      0.0169965517186557,
      0.0418726454696971,
      0.0869943233175112,
      0.174379363772168,
      0.359424190650142,
      0.560985893979806,
      0.668311672015201,
      0.732558239199989,
      0.775012208860522,
      0.805040850181433
    ),
    lower = c(
      1.12241894021745e-18,
      5.09339249618987e-11,
      1.32740806967643e-06,
      0.00184902676368667,
      0.0799018700417597,
      0.123958099214465,
      0.158036129471917,
      0.185704747928315,
      0.208501211387604,
      0.229567912809172
    ),
    upper = c(
      0.143583665639255,
      0.245303026802453,
      0.360085435656429,
      0.516600663765781,
      0.747845722027622,
      0.98955487547912,
      0.999751268420253,
      0.999991170082152,
      0.999999572019785,
      0.999999969284896
    )
  )
  expect_equal(actual1, expected1)

  actual2 <- fit(samples, ordinal_model, ordinal_data, grade = 2L)
  expected2 <- data.frame(
    dose = c(10, 20, 30, 40, 50, 60, 70, 80, 90, 100),
    middle = c(
      0.00412476400620383,
      0.0101382111236988,
      0.0214079947233582,
      0.0451117565616679,
      0.109763299010817,
      0.263997969766757,
      0.3896835368931,
      0.478636878941926,
      0.543355876084825,
      0.592187112686184
    ),
    lower = c(
      1.6913644976653e-19,
      5.88616083263532e-12,
      1.68625234045794e-07,
      0.000186336971589603,
      0.00581795834705745,
      0.0111783920222547,
      0.0158564916220977,
      0.0205520383385422,
      0.0259223988178678,
      0.0302442703337331
    ),
    upper = c(
      0.0379068820973744,
      0.0732476025866372,
      0.116354375951665,
      0.192820409730396,
      0.367021982729187,
      0.931198853611034,
      0.998334079601115,
      0.999938863108555,
      0.999996783314025,
      0.999999770151808
    )
  )
  expect_equal(actual2, expected2)
  expect_curve_intervals(function(...) {
    fit(
      samples,
      ordinal_model,
      ordinal_data,
      grade = 1L,
      ...
    )
  })
})

test_that("fit-Samples-LogisticLogNormalOrdinal fails gracefully with bad input", {
  ordinal_data <- DataOrdinal(
    doseGrid = seq(10, 100, 10),
    x = c(10, 20, 30, 40, 50, 50, 50),
    y = c(0L, 0L, 0L, 0L, 0L, 1L, 2L),
    ID = 1L:7L,
    cohort = as.integer(c(1:4, 5, 5, 5)),
    yCategories = c("No Tox" = 0L, "Sub tox AE" = 1L, "DLT" = 2L)
  )

  ordinal_model <- .DefaultLogisticLogNormalOrdinal()

  mcmc_options <- McmcOptions(
    rng_kind = "Mersenne-Twister",
    rng_seed = 195114
  )

  samples <- mcmc(ordinal_data, ordinal_model, mcmc_options)

  expect_error(
    fit(samples, ordinal_model, ordinal_data, grade = 1L, points = "bad"),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fit(samples, ordinal_model, ordinal_data, grade = 1L, middle = "bad"),
    "Assertion on 'middle' failed: Must be a function, not 'character'."
  )
  expect_error(
    fit(samples, ordinal_model, ordinal_data, grade = 1L, quantiles = "bad"),
    "Assertion on 'x' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fit(
      samples,
      ordinal_model,
      ordinal_data,
      grade = 1L,
      quantiles = c(-1, 0.75)
    ),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fit(
      samples,
      ordinal_model,
      ordinal_data,
      grade = 1L,
      quantiles = c(0.25, 2)
    ),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

# approximate ----

## Samples-GeneralModel ----

test_that("Samples-approximate works correctly", {
  skip_on_cran()

  data <- Data(
    x = c(3, 6, 10, 10, 10),
    y = c(0, 0, 0, 1, 0),
    ID = 1L:5L,
    cohort = c(3, 4, 5, 5, 5),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2))
  )

  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 303010
  )

  samples <- mcmc(data, model, options)

  posterior <- approximate(
    object = samples,
    model = model,
    data = data,
    logNormal = TRUE,
    control = list(threshold.stop = 0.1, max.time = 1, maxit = 1),
    verbose = FALSE
  )
  for (nm in slotNames(posterior$model)) {
    if (!is.function(slot(posterior$model, nm))) {
      expect_snap(slot(posterior$model, nm))
    }
  }
  expect_doppel("approximate282-samples", posterior$plot)

  model1 <- LogisticNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  posterior1 <- approximate(
    object = samples,
    model = model1,
    data = data,
    logNormal = TRUE,
    control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
  )
  for (nm in slotNames(posterior1$model)) {
    if (!is.function(slot(posterior1$model, nm))) {
      expect_snap(slot(posterior1$model, nm))
    }
  }
  expect_doppel("approximate1-samples", posterior1$plot)

  posterior2 <- approximate(
    object = samples,
    model = model1,
    data = data,
    logNormal = FALSE,
    control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
  )
  expect_snap_value(posterior2, style = "serialize")
  for (nm in slotNames(posterior2$model)) {
    if (!is.function(slot(posterior2$model, nm))) {
      expect_snap(slot(posterior2$model, nm))
    }
  }
  expect_doppel("approximate2-samples", posterior2$plot)
})

# plot ----

## Samples-GeneralModel ----

test_that("Approximate fails gracefully with bad input", {
  data <- Data(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 0, 0, 0, 0, 1, 0),
    ID = 1L:8L,
    cohort = c(0, 1, 2, 3, 4, 5, 5, 5),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2))
  )
  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 303010
  )
  samples <- mcmc(data, model, options)
  expect_error(
    plot(x = samples, y = model, data = data, showLegend = "NotLogical"),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
})

test_that("plot options use requested central statistic, interval and target", {
  samples <- h_as_samples(list(alpha0 = c(-2, 0, 1), alpha1 = c(1, 1, 1)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))
  plotted <- plot(
    samples,
    model,
    data,
    statistic = "median",
    level = 0.8,
    target = c(0.2, 0.35)
  )
  expected <- fit(
    samples,
    model,
    data,
    middle = median,
    quantiles = c(0.1, 0.9)
  )
  expect_equal(
    plotted$data$y,
    c(expected$middle, expected$lower, expected$upper) * 100
  )
  expect_true("80% Credible Interval" %in% levels(plotted$data$Type))
  expect_equal(length(plotted$layers), 3L)
  expect_equal(length(plot(samples, model, data, target = 0.3)$layers), 3L)
  expect_error(plot(samples, model, data, level = 1), "strictly")
  expect_error(plot(samples, model, data, target = c(0.5, 0.2)), "increasing")
})

test_that("samples probability plots accept ggplot2 themes", {
  samples <- h_as_samples(list(alpha0 = c(-2, 0, 1), alpha1 = c(1, 1, 1)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))
  themed <- plot(
    samples,
    model,
    data,
    dose_scale = "log",
    axis_ticks = "dosegrid"
  ) +
    ggplot2::theme_minimal(base_size = 17)

  expect_equal(themed$theme$text$size, 17)
  expect_s3_class(ggplot2::ggplot_build(themed), "ggplot_built")
})

test_that("samples plots display each requested credible interval", {
  samples <- h_as_samples(list(alpha0 = c(-2, -1, 0, 1, 2), alpha1 = rep(1, 5)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))
  levels <- c(0.8, 0.9, 0.95)
  labels <- paste0(
    format(100 * sort(levels, decreasing = TRUE), trim = TRUE),
    "% Credible Interval"
  )

  lines <- plot(samples, model, data, level = levels)
  expect_doppel("sample-intervals-general-model-line", lines)
  built_lines <- ggplot2::ggplot_build(lines)
  expect_equal(
    as.character(built_lines$plot$scales$get_scales("linetype")$get_breaks()),
    c("Estimate", labels)
  )
  expect_length(unique(built_lines$data[[1]]$linetype), 4L)
  for (i in seq_along(levels)) {
    expected <- fit(
      samples,
      model,
      data,
      quantiles = c((1 - levels[i]) / 2, (1 + levels[i]) / 2)
    )
    label <- paste0(format(100 * levels[i], trim = TRUE), "% Credible Interval")
    actual <- lines$data[as.character(lines$data$Type) == label, ]
    expect_equal(actual$y, c(expected$lower, expected$upper) * 100)
  }

  ribbon <- plot(samples, model, data, style = "ribbon", level = levels)
  expect_doppel("sample-intervals-general-model-ribbon", ribbon)
  built_ribbon <- ggplot2::ggplot_build(ribbon)
  expect_true(all(built_ribbon$data[[1]]$fill == "blue"))
  expect_true(all(built_ribbon$data[[2]]$colour == "red"))
  custom_ribbon <- plot(
    samples,
    model,
    data,
    style = "ribbon",
    level = levels,
    ribbon_colour = "forestgreen"
  )
  expect_true(all(
    ggplot2::ggplot_build(custom_ribbon)$data[[1]]$fill == "forestgreen"
  ))
  expect_equal(
    as.character(built_ribbon$plot$scales$get_scales("alpha")$get_breaks()),
    labels
  )
  expect_length(unique(built_ribbon$data[[1]]$alpha), 3L)
  for (label in labels) {
    expected <- lines$data[as.character(lines$data$Type) == label, ]
    actual <- ribbon$layers[[1]]$data
    actual <- actual[as.character(actual$Type) == label, ]
    expect_equal(actual$lower, expected$y[seq_along(data@doseGrid)])
    expect_equal(
      actual$upper,
      expected$y[length(data@doseGrid) + seq_along(data@doseGrid)]
    )
  }
  expect_equal(
    plot(
      samples,
      model,
      data,
      style = "ribbon",
      showLegend = FALSE
    )$scales$get_scales("alpha")$guide,
    "none"
  )
  expect_error(plot(samples, model, data, level = numeric()), "level")
  expect_error(plot(samples, model, data, level = c(0.8, 0.8)), "level")
  expect_error(plot(samples, model, data, level = c(0.8, 1)), "strictly")
  expect_error(plot(samples, model, data, style = "invalid"), "arg")
})

test_that("sample plot legends include the estimate in both styles", {
  samples <- h_as_samples(list(alpha0 = c(-2, 0, 1), alpha1 = c(1, 1, 1)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))

  for (style in c("line", "ribbon")) {
    for (show_legend in c(TRUE, FALSE)) {
      p <- plot(
        samples,
        model,
        data,
        style = style,
        showLegend = show_legend,
        level = c(0.9, 0.95)
      )
      path <- tempfile(fileext = ".svg")
      vdiffr::write_svg(p, path)
      svg <- paste(readLines(path), collapse = "\n")
      unlink(path)
      expect_identical(
        grepl(">Estimate</text>", svg, fixed = TRUE),
        show_legend
      )
      for (level in c("90%", "95%")) {
        label <- if (style == "ribbon") {
          level
        } else {
          paste(level, "Credible Interval")
        }
        expect_identical(
          grepl(paste0(">", label, "</text>"), svg, fixed = TRUE),
          show_legend
        )
      }
      if (style == "ribbon") {
        for (title in c("Line", "Credible Interval")) {
          expect_identical(
            grepl(paste0(">", title, "</text>"), svg, fixed = TRUE),
            show_legend
          )
        }
        expect_false(grepl(">Type</text>", svg, fixed = TRUE))
      }
    }
  }
})

test_that("ribbon plots show targets as dashed lines with a legend", {
  samples <- h_as_samples(list(alpha0 = c(-2, 0, 1), alpha1 = c(1, 1, 1)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))

  for (target in list(0.3, c(0.2, 0.35))) {
    for (show_legend in c(TRUE, FALSE)) {
      p <- plot(
        samples,
        model,
        data,
        style = "ribbon",
        target = target,
        showLegend = show_legend
      )
      built <- ggplot2::ggplot_build(p)
      expect_length(built$data, 4L)
      target_lines <- built$data[[4L]]
      expect_equal(target_lines$yintercept, target * 100)
      expect_true(all(target_lines$colour == "black"))
      expect_true(all(target_lines$linetype == "dashed"))
      expect_true(all(built$data[[2L]]$linetype == "solid"))

      path <- tempfile(fileext = ".svg")
      vdiffr::write_svg(p, path)
      svg <- paste(readLines(path), collapse = "\n")
      unlink(path)
      for (label in c("Line", "Estimate", "Target")) {
        expect_identical(
          grepl(paste0(">", label, "</text>"), svg, fixed = TRUE),
          show_legend
        )
      }
    }
  }

  range <- ggplot2::ggplot_build(plot(
    samples,
    model,
    data,
    target = c(0.2, 0.35)
  ))
  expect_equal(range$data[[3L]]$ymin, 20)
  expect_equal(range$data[[3L]]$ymax, 35)
  expect_equal(range$data[[3L]]$fill, "blue")
  single <- ggplot2::ggplot_build(plot(samples, model, data, target = 0.3))
  expect_equal(single$data[[3L]]$yintercept, 30)
  expect_equal(single$data[[3L]]$colour, "blue")
})

test_that("line plots include a single target in the Type legend", {
  samples <- h_as_samples(list(alpha0 = c(-2, 0, 1), alpha1 = c(1, 1, 1)))
  model <- LogisticNormal(mean = c(0, 1), cov = diag(2), ref_dose = 1)
  data <- Data(doseGrid = c(1, 2))

  for (show_legend in c(TRUE, FALSE)) {
    p <- plot(samples, model, data, target = 0.3, showLegend = show_legend)
    built <- ggplot2::ggplot_build(p)
    expect_equal(built$data[[3L]]$yintercept, 30)
    expect_equal(built$data[[3L]]$colour, "blue")
    expect_equal(built$data[[3L]]$linetype, "solid")
    expect_setequal(unique(built$data[[1L]]$linetype), c("solid", "dashed"))

    path <- tempfile(fileext = ".svg")
    vdiffr::write_svg(p, path)
    svg <- paste(readLines(path), collapse = "\n")
    unlink(path)
    for (label in c("Type", "Estimate", "95% Credible Interval", "Target")) {
      expect_identical(
        grepl(paste0(">", label, "</text>"), svg, fixed = TRUE),
        show_legend
      )
    }
  }
})

test_that("plot-Samples works correctly", {
  data <- Data(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 0, 0, 0, 0, 1, 0),
    ID = 1L:8L,
    cohort = c(0, 1, 2, 3, 4, 5, 5, 5),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2))
  )

  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 303010
  )
  samples <- mcmc(data, model, options)

  actual <- plot(x = samples, y = model, data = data)
  expect_doppel("plot-Samples", actual)

  actual1 <- plot(x = samples, y = model, data = data, showLegend = FALSE)
  expect_doppel("plot-Samples_showLegend-FALSE", actual1)
})

test_that("plot-Samples works specifically also for TwoDrugsCombo", {
  data <- h_get_data_combo()
  model <- h_get_two_drugs_combo()
  samples <- h_as_samples(list(
    alpha0 = matrix(
      c(-3.0, -3.5, -2.5, -3.0),
      nrow = 2L,
      byrow = TRUE,
      dimnames = list(NULL, model@drug_names)
    ),
    alpha1 = matrix(
      c(1.0, 1.2, 0.8, 1.1),
      nrow = 2L,
      byrow = TRUE,
      dimnames = list(NULL, model@drug_names)
    ),
    eta = c(0.0, 0.2)
  ))

  actual <- plot(samples, model, data)
  expect_s3_class(actual, "ggplot")

  actual1 <- plot(samples, model, data, showLegend = FALSE)
  expect_s3_class(actual1, "ggplot")
})

test_that("plot-Samples-DualEndpoint fails gracefully with bad input", {
  data <- DataDual(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10, 20, 20, 20, 40, 40, 40, 50, 50, 50),
    y = c(0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, 1, 1),
    w = c(
      0.31,
      0.42,
      0.59,
      0.45,
      0.6,
      0.7,
      0.55,
      0.6,
      0.52,
      0.54,
      0.56,
      0.43,
      0.41,
      0.39,
      0.34,
      0.38,
      0.21
    ),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    ID = 1L:17L,
    cohort = as.integer(c(1:5, rep(6:9, each = 3)))
  )
  model <- DualEndpointRW(
    mean = c(0, 1),
    cov = matrix(c(1, 0, 0, 1), nrow = 2),
    sigma2betaW = 0.01,
    sigma2W = c(a = 0.1, b = 0.1),
    rho = c(a = 1, b = 1),
    rw1 = TRUE
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 393015
  )
  samples <- mcmc(data, model, options)

  expect_error(
    plot(x = samples, y = model, data = data, extrapolate = "NotLogical"),
    "Assertion on 'extrapolate' failed: Must be of type 'logical', not 'character'."
  )
})

## Samples-DualEndpoint ----

test_that("plot-Samples-DualEndpoint works correctly", {
  data <- DataDual(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10, 20, 20, 20, 40, 40, 40, 50, 50, 50),
    y = c(0, 0, 0, 0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, 1, 1),
    w = c(
      0.31,
      0.42,
      0.59,
      0.45,
      0.6,
      0.7,
      0.55,
      0.6,
      0.52,
      0.54,
      0.56,
      0.43,
      0.41,
      0.39,
      0.34,
      0.38,
      0.21
    ),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    ID = 1L:17L,
    cohort = as.integer(c(1:5, rep(6:9, each = 3)))
  )
  model <- DualEndpointRW(
    mean = c(0, 1),
    cov = matrix(c(1, 0, 0, 1), nrow = 2),
    sigma2betaW = 0.01,
    sigma2W = c(a = 0.1, b = 0.1),
    rho = c(a = 1, b = 1),
    rw1 = TRUE
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 393015
  )
  samples <- mcmc(data, model, options)

  actual <- plot(x = samples, y = model, data = data)
  expect_doppel("plot-Samples-DataDual", actual)

  actual1 <- plot(x = samples, y = model, data = data, showLegend = FALSE)
  expect_doppel("plot-Samples-DataDual_showlegend-FALSE", actual1)

  actual2 <- plot(x = samples, y = model, data = data, extrapolate = FALSE)
  expect_doppel("plot-Samples-DataDual_extrapolate-FALSE", actual2)
  arrange_panels <- gridExtra::arrangeGrob
  local_mocked_bindings(
    arrangeGrob = function(...) list(...),
    .package = "gridExtra"
  )
  for (style in c("line", "ribbon")) {
    panels <- plot(
      samples,
      model,
      data = data,
      style = style,
      level = c(0.5, 0.9),
      statistic = "median",
      ribbon_colour = "green",
      showLegend = FALSE,
      extrapolate = FALSE
    )
    expected <- fit(samples, model, data, middle = median)
    expect_equal(
      panels[[1]]$data$y[panels[[1]]$data$group == "mean"],
      expected$middle * 100
    )
    used <- seq_len(max(data@xLevel))
    expect_equal(
      panels[[2]]$data$y[panels[[2]]$data$group == "mean"],
      expected$middleBiomarker[used]
    )
    expect_equal(unique(panels[[2]]$data$x), data@doseGrid[used])
    expect_doppel(
      paste("sample-intervals-dual-endpoint", style),
      arrange_panels(panels[[1]], panels[[2]], ncol = 2)
    )
    for (panel in panels[1:2]) {
      expect_equal(nlevels(panel$data$Type), 3L)
      expect_silent(ggplot2::ggplot_build(panel))
      if (style == "ribbon") {
        expect_identical(panel$layers[[1]]$aes_params$fill, "green")
        expect_identical(panel$scales$get_scales("alpha")$guide, "none")
      }
    }
  }
})

## Samples-LogisticIndepBeta ----

test_that("fit-Samples-LogisticIndepBeta fails gracefully with bad input", {
  data <- Data(
    ID = 1L:8L,
    cohort = as.integer(c(1, 2, 2, 3, 4, 5, 6, 7)),
    x = c(25, 50, 50, 75, 150, 200, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    doseGrid = seq(from = 25, to = 300, by = 25)
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 405017
  )
  samples <- mcmc(data, model, options)
  expect_error(
    fit(object = samples, model = model, data = data, points = "NotNumeric"),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fit(object = samples, model = model, data = data, quantiles = c(0.1, 99)),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fit(
      object = samples,
      model = model,
      data = data,
      quantiles = c(0.1, 0.2, 0.3)
    ),
    "Assertion on 'quantiles' failed: Must have length 2, but has length 3."
  )
})

## plot-ModelEffNoSamples ----

test_that("plot-ModelEffNoSamples works correctly", {
  data <- DataDual(
    x = c(25, 50, 50, 75, 100, 100, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = as.integer(c(1, 2, 2, 3, 4, 4, 5, 6))
  )
  Effmodel <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  result <- plot(x = data, y = Effmodel)
  expect_doppel("samples-plot-modeleff-nosamples", result)
})

# fit ----

## Samples-LogisticIndepBeta ----

test_that("fit-Samples-LogisticIndepBeta works", {
  data <- Data(
    ID = 1L:8L,
    cohort = as.integer(c(1, 2, 2, 3, 4, 5, 6, 7)),
    x = c(25, 50, 50, 75, 150, 200, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    doseGrid = seq(from = 25, to = 300, by = 25)
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 2000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 405017
  )
  samples <- mcmc(data, model, options)

  actual <- fit(
    object = samples,
    model = model,
    data = data,
    quantiles = c(0.1, 0.9)
  )
  expect_snap(actual)
})

## Samples-Effloglog ----

test_that("fit-Samples-Effloglog works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(burnin = 100, step = 2, samples = 200)
  samples <- mcmc(
    data = data,
    model = model,
    options = options,
    rng_kind = "Mersenne-Twister",
    rng_seed = 303012
  )
  actual <- fit(object = samples, model = model, data = data)
  expect_snap(actual)

  actual1 <- fit(object = samples, model = model, data = data, middle = median)
  expect_snap(actual1)
  expect_curve_intervals(function(...) fit(samples, model, data, ...))
})

test_that("fit-Samples-Effloglog fails gracefully with bad input", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(burnin = 100, step = 2, samples = 200)
  samples <- mcmc(
    data = data,
    model = model,
    options = options,
    rng_kind = "Mersenne-Twister",
    rng_seed = 303012
  )
  expect_error(
    fit(object = samples, model = model, data = data, points = "NotNumeric"),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fit(object = samples, model = model, data = data, quantiles = c(0.1, 99)),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fit(
      object = samples,
      model = model,
      data = data,
      quantiles = c(0.1, 0.2, 0.3)
    ),
    "Assertion on 'quantiles' failed: Must have length 2, but has length 3."
  )
})

## Samples-EffFlexi ----

test_that("fit-Samples-EffFlexi works correctly", {
  skip_on_cran()

  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- EffFlexi(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    sigma2W = c(a = 0.1, b = 0.1),
    sigma2betaW = c(a = 20, b = 50),
    rw1 = FALSE,
    data = data
  )
  options <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 574712
  )
  samples <- mcmc(data = data, model = model, options = options)

  actual <- fit(object = samples, model = model, data = data)
  expect_snap(actual)

  actual1 <- fit(object = samples, model = model, data = data, middle = median)
  expect_snap(actual1)
  expect_curve_intervals(function(...) fit(samples, model, data, ...))
})

test_that("fit-Samples-EffFlexi fails gracefully with bad input", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- EffFlexi(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    sigma2W = c(a = 0.1, b = 0.1),
    sigma2betaW = c(a = 20, b = 50),
    rw1 = FALSE,
    data = data
  )
  options <- McmcOptions(burnin = 100, step = 2, samples = 200)
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_kind = "Mersenne-Twister",
    rng_seed = 574712
  )
  samples <- mcmc(data = data, model = model, options = options)

  expect_error(
    fit(object = samples, model = model, data = data, points = "NotNumeric"),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fit(object = samples, model = model, data = data, quantiles = c(0.1, 99)),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fit(
      object = samples,
      model = model,
      data = data,
      quantiles = c(0.1, 0.2, 0.3)
    ),
    "Assertion on 'quantiles' failed: Must have length 2, but has length 3."
  )
})

# fitGain ----

## Samples ----

test_that("fitGain-Samples works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )

  Effmodel <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 195612
  )

  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )

  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = options)
  Effsamples <- mcmc(data = data, model = Effmodel, options = options)

  actual <- fitGain(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data
  )

  expect_snap(actual)
  expect_curve_intervals(function(...) {
    fitGain(
      DLEmodel,
      DLEsamples,
      Effmodel,
      Effsamples,
      data,
      ...
    )
  })
})

test_that("fitGain-Samples fails gracefully with bad input", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )

  Effmodel <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 195612
  )

  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )

  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = options)
  Effsamples <- mcmc(data = data, model = Effmodel, options = options)

  expect_error(
    fitGain(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      points = "NotNumeric"
    ),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fitGain(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      quantiles = c(0.1, 99)
    ),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fitGain(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      quantiles = c(0.1, 0.2, 0.3)
    ),
    "Assertion on 'quantiles' failed: Must have length 2, but has length 3."
  )
})

## Samples-DataDual ----

test_that("fitGain-Samples-ModelEff works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )

  Effmodel <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 431609
  )
  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )

  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = options)
  Effsamples <- mcmc(data = data, model = Effmodel, options = options)

  actual <- fitGain(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data
  )

  expect_snap(actual)
})

test_that("fitGain-Samples-ModelEff fails gracefully with bad input", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )

  Effmodel <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 431609
  )
  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )

  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = options)
  Effsamples <- mcmc(data = data, model = Effmodel, options = options)

  expect_error(
    fitGain(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      points = "NotNumeric"
    ),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'."
  )
  expect_error(
    fitGain(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      quantiles = c(0.1, 99)
    ),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fitGain(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      quantiles = c(0.1, 0.2, 0.3)
    ),
    "Assertion on 'quantiles' failed: Must have length 2, but has length 3."
  )
})

# plot ----

## Samples-GeneralModel ----

test_that("Check that plot-Samples-ModelTox fails gracefully with bad input", {
  data <- Data(
    x = c(25, 50, 50, 75, 150, 200, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    doseGrid = seq(from = 25, to = 300, by = 25),
    ID = 1L:8L,
    cohort = as.integer(c(1, 2, 2, 3:7))
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  options <- McmcOptions(burnin = 100, step = 2, samples = 200)
  samples <- mcmc(data = data, model = model, options = options)

  expect_error(
    plot(x = samples, y = model, data = data, showLegend = "NotLogical"),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
})

test_that("Check that plot-Samples-ModelTox works correctly", {
  data <- Data(
    x = c(25, 50, 50, 75, 150, 200, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    doseGrid = seq(from = 25, to = 300, by = 25),
    ID = 1L:8L,
    cohort = as.integer(c(1, 2, 2, 3:7))
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 565409
  )
  samples <- mcmc(data = data, model = model, options = options)

  actual <- plot(x = samples, y = model, data = data)
  expect_doppel("plot-Samples-ModelTox", actual)

  actual1 <- plot(x = samples, y = model, data = data, showLegend = FALSE)
  expect_doppel("plot-Samples-ModelTox_showlegend-FALSE", actual1)
  for (style in c("line", "ribbon")) {
    p <- plot(
      samples,
      model,
      data = data,
      style = style,
      level = c(0.8, 0.95),
      statistic = "median",
      ribbon_colour = "green",
      showLegend = FALSE
    )
    expected <- fit(samples, model, data, middle = median)
    multiplier <- if (is(model, "ModelTox")) 100 else 1
    expect_equal(p$data$y[p$data$group == "mean"], expected$middle * multiplier)
    expect_equal(nlevels(p$data$Type), 3L)
    expect_silent(ggplot2::ggplot_build(p))
    expect_doppel(paste("sample-intervals", class(model)[1L], style), p)
    if (style == "ribbon") {
      expect_identical(p$layers[[1]]$aes_params$fill, "green")
      expect_identical(p$scales$get_scales("alpha")$guide, "none")
    }
  }
})

## Samples-LogisticLogNormalGrouped ----

test_that("plot-Samples works specifically also for LogisticLogNormalGrouped", {
  mcmcOptions <- McmcOptions(samples = 3)
  samples <- Samples(
    data = list(
      alpha0 = -1:1,
      delta0 = c(0, 1, -1),
      alpha1 = -1:1,
      delta1 = c(-1, 0, 2)
    ),
    options = mcmcOptions
  )
  model <- .DefaultLogisticLogNormalGrouped()
  emptyData <- Data(doseGrid = seq(0.5, 10, by = 0.1))

  result <- expect_silent(plot(samples, model, emptyData, group = "combo"))
  expect_doppel("plot-Samples-LogisticLogNormalGrouped", result)
})

## Samples-DataDual ----

test_that("Check that plot-Samples-ModelEff fails gracefully with bad input", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_kind = "Mersenne-Twister",
    rng_seed = 565409
  )
  samples <- mcmc(data = data, model = model, options = options)

  expect_error(
    plot(x = samples, y = model, data = data, showLegend = "NotLogical"),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
})

test_that("Check that plot-Samples-ModelEff works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_kind = "Mersenne-Twister",
    rng_seed = 565409
  )
  samples <- mcmc(data = data, model = model, options = options)

  actual <- plot(x = samples, y = model, data = data)
  expect_doppel("plot-Samples-ModelEff", actual)

  actual1 <- plot(x = samples, y = model, data = data, showLegend = FALSE)
  expect_doppel("plot-Samples-ModelEff_showlegend-FALSE", actual1)
  for (style in c("line", "ribbon")) {
    p <- plot(
      samples,
      model,
      data = data,
      style = style,
      level = c(0.8, 0.95),
      statistic = "median",
      ribbon_colour = "green",
      showLegend = FALSE
    )
    expected <- fit(samples, model, data, middle = median)
    multiplier <- if (is(model, "ModelTox")) 100 else 1
    expect_equal(p$data$y[p$data$group == "mean"], expected$middle * multiplier)
    expect_equal(nlevels(p$data$Type), 3L)
    expect_silent(ggplot2::ggplot_build(p))
    expect_doppel(paste("sample-intervals", class(model)[1L], style), p)
    if (style == "ribbon") {
      expect_identical(p$layers[[1]]$aes_params$fill, "green")
      expect_identical(p$scales$get_scales("alpha")$guide, "none")
    }
  }
})

## Samples-DataDual-ModelEffloglog ----

test_that("Check that plot-Samples-ModelEffloglog fails gracefully with bad input", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_kind = "Mersenne-Twister",
    rng_seed = 565409
  )
  samples <- mcmc(data = data, model = model, options = options)

  expect_error(
    plot(x = samples, y = model, data = data, showLegend = "NotLogical"),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
})

test_that("Check that plot-Samples-ModelEffloglog works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_kind = "Mersenne-Twister",
    rng_seed = 565409
  )
  samples <- mcmc(data = data, model = model, options = options)

  actual <- plot(x = samples, y = model, data = data)
  expect_doppel("plot-Samples-ModelEffloglog", actual)

  actual1 <- plot(x = samples, y = model, data = data, showLegend = FALSE)
  expect_doppel("plot-Samples-ModelEffloglog_showlegend-FALSE", actual1)
  for (style in c("line", "ribbon")) {
    p <- plot(
      samples,
      model,
      data = data,
      style = style,
      level = c(0.8, 0.95),
      statistic = "median",
      ribbon_colour = "green",
      showLegend = FALSE
    )
    expected <- fit(samples, model, data, middle = median)
    multiplier <- if (is(model, "ModelTox")) 100 else 1
    expect_equal(p$data$y[p$data$group == "mean"], expected$middle * multiplier)
    expect_equal(nlevels(p$data$Type), 3L)
    expect_silent(ggplot2::ggplot_build(p))
    if (style == "ribbon") {
      expect_identical(p$layers[[1]]$aes_params$fill, "green")
      expect_identical(p$scales$get_scales("alpha")$guide, "none")
    }
  }
})

# plot

## Samples-GeneralModel-Missing----

test_that("Check that plot-Samples-ModelEffNoSamples fails gracefully with bad input", {
  data <- Data(
    x = c(25, 50, 50, 75, 100, 100, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    doseGrid = seq(25, 300, 25),
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )

  expect_error(
    plot(y = model, x = data, showLegend = "NotLogical"),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
})

test_that("Check that plot-Samples-ModelEffNoSamples works correctly", {
  data <- Data(
    x = c(25, 50, 50, 75, 100, 100, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    doseGrid = seq(25, 300, 25),
    ID = 1L:8L,
    cohort = 1L:8L
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )

  actual <- plot(y = model, x = data)
  expect_doppel("plot-Samples-ModelEffNoSamples", actual)

  actual1 <- plot(y = model, x = data, showLegend = FALSE)
  expect_doppel("plot-Samples-ModelEffNoSamples_showlegend-FALSE", actual1)
})

# plotGain ----

## ModelTox-Samples-ModelEff-Samples ----

test_that("plotGain-ModelTox-Samples-ModelEff-Samples works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  Effmodel <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    const = 0
  )
  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  optionsDLE <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 114810
  )
  optionsTox <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 265310
  )
  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = optionsDLE)
  Effsamples <- mcmc(data = data, model = Effmodel, options = optionsTox)
  actual <- plotGain(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data
  )
  expect_doppel("plotGain-ModelTox-Samples-ModelEff-Samples", actual)
})

## ModelTox-Missing-ModelEff-Missing ----

test_that("plotGain-ModelTox-Missing-ModelEff-Missing works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  Effmodel <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  actual <- plotGain(
    DLEmodel = DLEmodel,
    Effmodel = Effmodel,
    data = data
  )
  expect_doppel("plotGain-ModelTox-Missing-ModelEff-Missing", actual)
})

# plotDualResponses ----

## Samples ----

test_that("plotDualResponses fails gracefully with bad arguments", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  Effmodel <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  optionsDLE <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 284211
  )
  optionsEff <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 374211
  )
  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = optionsDLE)
  Effsamples <- mcmc(data = data, model = Effmodel, options = optionsEff)
  expect_error(
    plotDualResponses(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      extrapolate = "NotLogical"
    ),
    "Assertion on 'extrapolate' failed: Must be of type 'logical', not 'character'."
  )
  expect_error(
    plotDualResponses(
      DLEmodel = DLEmodel,
      DLEsamples = DLEsamples,
      Effmodel = Effmodel,
      Effsamples = Effsamples,
      data = data,
      showLegend = "NotLogical"
    ),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
})

test_that("plotDualResponses works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  Effmodel <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  data1 <- Data(
    x = data@x,
    y = data@y,
    doseGrid = data@doseGrid,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  optionsDLE <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 284211
  )
  optionsEff <- McmcOptions(
    burnin = 1000,
    step = 2,
    samples = 10000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 374211
  )
  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = optionsDLE)
  Effsamples <- mcmc(data = data, model = Effmodel, options = optionsEff)

  actual <- plotDualResponses(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data
  )
  expect_doppel("plotDualResponses", actual)

  actual1 <- plotDualResponses(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data,
    extrapolate = FALSE
  )
  expect_doppel("plotDualResponses_extrapolate-FALSE", actual1)

  actual2 <- plotDualResponses(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data,
    showLegend = TRUE
  )
  expect_doppel("plotDualResponses_showlegend-TRUE", actual2)

  actual3 <- plotDualResponses(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data,
    showLegend = TRUE,
    extrapolate = FALSE
  )
  expect_doppel("plotDualResponses_TRUE_FALSE", actual3)
  arrange_panels <- gridExtra::arrangeGrob
  local_mocked_bindings(
    arrangeGrob = function(...) list(...),
    .package = "gridExtra"
  )
  for (style in c("line", "ribbon")) {
    panels <- plotDualResponses(
      DLEmodel,
      DLEsamples,
      Effmodel,
      Effsamples,
      data,
      style = style,
      level = c(0.5, 0.9),
      statistic = "median",
      ribbon_colour = "green",
      showLegend = FALSE,
      extrapolate = FALSE
    )
    expected <- fit(
      Effsamples,
      Effmodel,
      data,
      points = data@doseGrid[seq_len(max(data@xLevel))],
      middle = median
    )
    expect_equal(
      panels[[2]]$data$y[panels[[2]]$data$group == "mean"],
      expected$middle
    )
    expect_doppel(
      paste("sample-intervals-dual-responses", style),
      arrange_panels(panels[[1]], panels[[2]], ncol = 2)
    )
    for (panel in panels[1:2]) {
      expect_equal(nlevels(panel$data$Type), 3L)
      expect_silent(ggplot2::ggplot_build(panel))
      if (style == "ribbon") {
        expect_identical(panel$layers[[1]]$aes_params$fill, "green")
        expect_identical(panel$scales$get_scales("alpha")$guide, "none")
      }
    }
  }
})

test_that("plotDualResponses-ModelTox-Missing-ModelEff-Missing works as expected", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    doseGrid = seq(25, 300, 25),
    placebo = FALSE,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  Effmodel <- Effloglog(
    eff = c(1.223, 2.513),
    eff_dose = c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data
  )
  actual <- plotDualResponses(
    DLEmodel = DLEmodel,
    Effmodel = Effmodel,
    data = data
  )
  expect_doppel("plotDualResponses-ModelTox-ModelEff", actual)
})

# fitPEM ----

## Samples-DALogisticLogNormal-DataDA ----

test_that("fitPEM-Samples-DALogisticLogNormal-DataDA fails gracefully with bad input", {
  skip_on_cran()

  data <- DataDA(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 1, 1, 0, 0, 1, 0),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    u = c(42, 30, 15, 5, 20, 25, 30, 60),
    t0 = c(0, 15, 30, 40, 55, 70, 75, 85),
    Tmax = 60,
    ID = 1L:8L,
    cohort = as.integer(c(1:5, 6, 6, 6))
  )
  npiece_ <- 10
  lambda_prior <- function(k) {
    npiece_ / (data@Tmax * (npiece_ - k + 0.5))
  }
  model <- DALogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56,
    npiece = npiece_,
    l = as.numeric(t(apply(
      as.matrix(c(1:npiece_), 1, npiece_),
      2,
      lambda_prior
    ))),
    c_par = 2
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 225013
  )
  samples <- mcmc(data, model, options)

  expect_error(
    fitted <- fitPEM(samples, model, data, quantiles = c(35, 0.975)),
    "Assertion on 'quantiles' failed: Must be sorted."
  )
  expect_error(
    fitted <- fitPEM(samples, model, data, quantiles = c(0.025, 975)),
    "Assertion on 'quantiles' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    fitted <- fitPEM(samples, model, data, quantiles = c(0.025, 0.6, 975)),
    "Assertion on 'quantiles' failed: Must have length 2, but has length 3."
  )
  expect_error(
    fitted <- fitPEM(
      samples,
      model,
      data,
      quantiles = c(0.025, 0.975),
      hazard = "NotLogical"
    ),
    "Assertion on 'hazard' failed: Must be of type 'logical', not 'character'."
  )
})

## Samples-DALogisticLogNormal-DataDA ----

test_that("fitPEM-Samples-DALogisticLogNormal-DataDA works correctly", {
  skip_on_cran()

  data <- DataDA(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 1, 1, 0, 0, 1, 0),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    u = c(42, 30, 15, 5, 20, 25, 30, 60),
    t0 = c(0, 15, 30, 40, 55, 70, 75, 85),
    Tmax = 60,
    ID = 1L:8L,
    cohort = as.integer(c(1:5, 6, 6, 6))
  )
  npiece_ <- 10
  lambda_prior <- function(k) {
    npiece_ / (data@Tmax * (npiece_ - k + 0.5))
  }
  model <- DALogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56,
    npiece = npiece_,
    l = as.numeric(t(apply(
      as.matrix(c(1:npiece_), 1, npiece_),
      2,
      lambda_prior
    ))),
    c_par = 2
  )
  options <- McmcOptions(
    burnin = 500,
    step = 2,
    samples = 5000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 225013
  )
  samples <- mcmc(data, model, options)

  actual <- fitPEM(samples, model, data)
  expect_snap(actual)

  actual1 <- fitPEM(samples, model, data, middle = median)
  expect_snap(actual1)

  actual2 <- fitPEM(samples, model, data, quantiles = c(0.2, 0.8))
  expect_snap(actual2)

  actual3 <- fitPEM(samples, model, data, hazard = TRUE)
  expect_snap(actual3)
  expect_curve_intervals(function(...) fitPEM(samples, model, data, ...))
  expect_curve_intervals(function(...) {
    fitPEM(samples, model, data, hazard = TRUE, ...)
  })
})

test_that("plot-Samples-DALogisticNormal fails gracefully with bad input", {
  data <- DataDA(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 1, 1, 0, 0, 1, 0),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    u = c(42, 30, 15, 5, 20, 25, 30, 60),
    t0 = c(0, 15, 30, 40, 55, 70, 75, 85),
    Tmax = 60,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  npiece_ <- 10
  lambda_prior <- function(k) {
    npiece_ / (data@Tmax * (npiece_ - k + 0.5))
  }

  model <- DALogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56,
    npiece = npiece_,
    l = as.numeric(t(apply(
      as.matrix(c(1:npiece_), 1, npiece_),
      2,
      lambda_prior
    ))),
    c_par = 2
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 1000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 552914
  )
  samples <- mcmc(data, model, options)

  expect_error(
    plot(samples, model, data, showLegend = "NotLogical"),
    "Assertion on 'showLegend' failed: Must be of type 'logical', not 'character'."
  )
  expect_error(
    plot(samples, model, data, hazard = "NotLogical"),
    "Assertion on 'hazard' failed: Must be of type 'logical', not 'character'."
  )
})

# plot ----

## Samples-DALogisticLogNormal-DataDA

test_that("plot-Samples-DALogisticNormal works correctly", {
  skip_on_cran()

  data <- DataDA(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 1, 1, 0, 0, 1, 0),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    u = c(42, 30, 15, 5, 20, 25, 30, 60),
    t0 = c(0, 15, 30, 40, 55, 70, 75, 85),
    Tmax = 60,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  npiece_ <- 10
  lambda_prior <- function(k) {
    npiece_ / (data@Tmax * (npiece_ - k + 0.5))
  }

  model <- DALogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56,
    npiece = npiece_,
    l = as.numeric(t(apply(
      as.matrix(c(1:npiece_), 1, npiece_),
      2,
      lambda_prior
    ))),
    c_par = 2
  )

  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 1000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 552914
  )
  samples <- mcmc(data, model, options)

  actual <- plot(samples, model, data)
  expect_doppel("plot-Samples-DALogisticLogNormal", actual)

  actual1 <- plot(samples, model, data, hazard = TRUE)
  expect_doppel("plot-Samples-DALogisticLogNormal_hazard-TRUE", actual1)

  actual2 <- plot(samples, model, data, showLegend = FALSE)
  expect_doppel("plot-Samples-DALogisticLogNormal_showLegend-FALSE", actual2)

  actual3 <- plot(samples, model, data, showLegend = FALSE, hazard = TRUE)
  expect_doppel("plot-Samples-DALogisticLogNormal_TRUE_FALSE", actual3)
  arrange_panels <- gridExtra::arrangeGrob
  local_mocked_bindings(
    arrangeGrob = function(...) list(...),
    .package = "gridExtra"
  )
  for (style in c("line", "ribbon")) {
    panels <- plot(
      samples,
      model,
      data = data,
      style = style,
      level = c(0.5, 0.9),
      statistic = "median",
      ribbon_colour = "green",
      showLegend = FALSE
    )
    expected <- fitPEM(samples, model, data, middle = median)
    expect_equal(
      panels[[2]]$data$y[panels[[2]]$data$group == "mean"],
      expected$middle * 100
    )
    expect_doppel(
      paste("sample-intervals-pem", style),
      arrange_panels(panels[[1]], panels[[2]], ncol = 2)
    )
    for (panel in panels[1:2]) {
      expect_equal(nlevels(panel$data$Type), 3L)
      expect_silent(ggplot2::ggplot_build(panel))
      if (style == "ribbon") {
        expect_identical(panel$layers[[1]]$aes_params$fill, "green")
        expect_identical(panel$scales$get_scales("alpha")$guide, "none")
      }
    }
  }
})

test_that("Approximate fails gracefully with bad input", {
  data <- DataDA(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 1, 1, 0, 0, 1, 0),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2)),
    u = c(42, 30, 15, 5, 20, 25, 30, 60),
    t0 = c(0, 15, 30, 40, 55, 70, 75, 85),
    Tmax = 60,
    ID = 1L:8L,
    cohort = 1L:8L
  )
  npiece_ <- 10
  lambda_prior <- function(k) {
    npiece_ / (data@Tmax * (npiece_ - k + 0.5))
  }

  model <- DALogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56,
    npiece = npiece_,
    l = as.numeric(t(apply(
      as.matrix(c(1:npiece_), 1, npiece_),
      2,
      lambda_prior
    ))),
    c_par = 2
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 1000,
    rng_kind = "Mersenne-Twister",
    rng_seed = 552914
  )
  samples <- mcmc(data, model, options)

  expect_error(
    approximate(
      object = samples,
      model = model,
      data = data,
      logNormal = "NotLogical",
      control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
    ),
    "Assertion on 'logNormal' failed: Must be of type 'logical', not 'character'"
  )
  expect_error(
    approximate(
      object = samples,
      model = model,
      data = data,
      verbose = "NotLogical",
      control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
    ),
    "Assertion on 'verbose' failed: Must be of type 'logical', not 'character'"
  )
  expect_error(
    approximate(
      object = samples,
      model = model,
      data = data,
      create_plot = "NotLogical",
      control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
    ),
    "Assertion on 'create_plot' failed: Must be of type 'logical', not 'character'"
  )
  expect_error(
    approximate(
      object = samples,
      model = model,
      data = data,
      refDose = "NotNumeric",
      control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
    ),
    "Assertion on 'refDose' failed: Must be of type 'numeric', not 'character'"
  )
  expect_error(
    approximate(
      object = samples,
      model = model,
      data = data,
      points = c(1:5, "NotNumeric"),
      control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
    ),
    "Assertion on 'points' failed: Must be of type 'numeric', not 'character'"
  )
})

test_that("approximate works correctly", {
  data <- Data(
    x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
    y = c(0, 0, 0, 0, 0, 0, 1, 0),
    ID = 1L:8L,
    cohort = c(0, 1, 2, 3, 4, 5, 5, 5),
    doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2))
  )

  model <- LogisticLogNormal(
    mean = c(-0.85, 1),
    cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
    ref_dose = 56
  )

  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 2000,
    rng_seed = 544914,
    rng_kind = "Mersenne-Twister"
  )

  samples <- mcmc(data, model, options)

  actual <- approximate(
    object = samples,
    model = model,
    data = data,
    control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
  )

  expect_equal(length(actual), 2)
  expect_set_equal(names(actual), c("model", "plot"))
  for (slot_name in slotNames(actual$model)) {
    if (!is.function(slot(actual$model, slot_name))) {
      expect_snap(slot(actual$model, slot_name))
    }
  }
  expect_doppel("approximate-Samples", actual$plot)

  actual1 <- approximate(
    object = samples,
    model = model,
    data = data,
    create_plot = FALSE,
    control = list(threshold.stop = 0.1, max.time = 1, maxit = 1)
  )
  expect_equal(length(actual1), 1)
  expect_set_equal(names(actual1), c("model"))
})

test_that("fit-Samples-LogisticIndepBeta works correctly", {
  data <- Data(
    x = c(25, 50, 50, 75, 150, 200, 225, 300),
    y = c(0, 0, 0, 0, 1, 1, 1, 1),
    ID = 1:8,
    cohort = c(1, 2, 2, 3, 4, 5, 6, 7),
    doseGrid = seq(from = 25, to = 300, by = 25)
  )
  model <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_seed = 52513,
    rng_kind = "Mersenne-Twister"
  )
  samples <- mcmc(data, model, options)

  actual <- fit(object = samples, model = model, data = data)
  expect_snap(actual)
  expect_curve_intervals(function(...) fit(samples, model, data, ...))
})

test_that("fitGain-Samples-LogisticIndepBeta works correctly", {
  data <- DataDual(
    x = c(25, 50, 25, 50, 75, 300, 250, 150),
    y = c(0, 0, 0, 0, 0, 1, 1, 0),
    w = c(0.31, 0.42, 0.59, 0.45, 0.6, 0.7, 0.6, 0.52),
    ID = 1:8,
    cohort = 1:8,
    doseGrid = seq(25, 300, 25),
    placebo = FALSE
  )
  DLEmodel <- LogisticIndepBeta(
    binDLE = c(1.05, 1.8),
    DLEweights = c(3, 3),
    DLEdose = c(25, 300),
    data = data
  )
  Effmodel <- Effloglog(
    c(1.223, 2.513),
    c(25, 300),
    nu = c(a = 1, b = 0.025),
    data = data,
    c = 0
  )
  options <- McmcOptions(
    burnin = 100,
    step = 2,
    samples = 200,
    rng_seed = 52513,
    rng_kind = "Mersenne-Twister"
  )
  data1 <- Data(
    x = data@x,
    y = data@y,
    ID = data@ID,
    cohort = data@cohort,
    doseGrid = data@doseGrid
  )

  DLEsamples <- mcmc(data = data1, model = DLEmodel, options = options)
  Effsamples <- mcmc(data = data, model = Effmodel, options = options)

  actual <- fitGain(
    DLEmodel = DLEmodel,
    DLEsamples = DLEsamples,
    Effmodel = Effmodel,
    Effsamples = Effsamples,
    data = data
  )

  expect_snap(actual)
})

# tidy ----

test_that("tidy-Samples works correctly", {
  obj <- mcmc(
    data = .DefaultData(),
    model = .DefaultLogisticLogNormal(),
    options = McmcOptions(
      burnin = 250,
      samples = 1000,
      rng_seed = 353209,
      rng_kind = "Mersenne-Twister"
    )
  )
  result <- tidy(obj)

  expectedOptions <- tibble::tibble(
    iterations = 2250L,
    burnin = 250L,
    step = 2L,
    rng_kind = "base::Mersenne-Twister",
    rng_seed = 353209L
  )
  class(expectedOptions) <- c("tbl_McmcOptions", "tbl_df", "tbl", "data.frame")
  expect_equal(result$options, expectedOptions)

  expectedDataFirstTenRows <- tibble::tibble(
    Iteration = 1:10,
    Chain = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L),
    alpha0 = c(
      -1.63262086055041,
      -1.63262086055041,
      -1.63262086055041,
      -1.33549384878429,
      -1.95427604510981,
      -1.95427604510981,
      -0.843663679067708,
      -0.843663679067708,
      -1.01654812581579,
      -0.101423370381754
    ),
    alpha1 = c(
      4.03636332974297,
      4.03636332974297,
      4.03636332974297,
      2.83690384878544,
      11.6182748891346,
      11.6182748891346,
      3.19781065120341,
      3.19781065120341,
      4.34551768607469,
      2.21681163774227
    ),
    nChains = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L),
    nParameters = c(1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L),
    nIterations = c(
      2250L,
      2250L,
      2250L,
      2250L,
      2250L,
      2250L,
      2250L,
      2250L,
      2250L,
      2250L
    ),
    nBurnin = c(250L, 250L, 250L, 250L, 250L, 250L, 250L, 250L, 250L, 250L),
    nThin = c(2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L, 2L),
    parallel = c(
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE,
      FALSE
    )
  )
  expect_equal(head(result$data, 10), expectedDataFirstTenRows)
})
