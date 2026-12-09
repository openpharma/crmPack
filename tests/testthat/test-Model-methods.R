# show-HierarchicalModel ----

test_that("show-HierarchicalModel works correctly", {
  expect_snapshot(show(.DefaultHierarchicalModel()))
})

# doseFunction ----

## GeneralModel ----

test_that("doseFunction-GeneralModel returns correct dose function", {
  model <- h_get_logistic_log_normal()
  samples <- Samples(
    list(alpha0 = 1, alpha1 = 2),
    options = McmcOptions(samples = 1)
  )

  dose_fun <- doseFunction(model, alpha0 = 1, alpha1 = 2)
  dose_fun <- h_covr_detrace(dose_fun)
  dose_fun_env <- environment(dose_fun)

  expect_function(doseFunction, args = c("model", "..."), null.ok = FALSE)
  expect_function(dose_fun, args = c("x", "..."), null.ok = FALSE)

  # Body of `dose_fun` must be a `dose` method with `x`, `model` and `samples` args.
  dose_fun_body <- as.list(body(dose_fun)[[2]])
  expect_identical(as.character(dose_fun_body[[1]]), "dose")
  expect_subset(c("x", "model", "samples"), names(dose_fun_body))

  # Check that correct objects were assigned to `x` and `model` args of `dose`.
  expect_identical(as.character(dose_fun_body$x), "x")
  expect_identical(as.character(dose_fun_body$model), "model")

  # Objects that were assigned to `model` and `samples` args of `dose` method
  # must exist in the `dose_fun` environment.
  samples_obj_name <- as.character(dose_fun_body$samples)
  expect_subset(c("model", samples_obj_name), ls(envir = dose_fun_env))

  # The objects that were assigned to `model` and `samples` args of `dose` method
  # must be as expected.
  expect_identical(dose_fun_env$model, model)
  expect_identical(dose_fun_env[[samples_obj_name]], samples)
})

test_that("doseFunction-GeneralModel returns correct dose function for matrix param", {
  model <- h_get_logistic_log_normal_mix()
  samples <- Samples(
    list(
      alpha0 = matrix(
        c(-0.94, -0.94, -2.37, -2.37, -0.67, -0.67, -1.28, -1.08),
        nrow = 4
      ),
      alpha1 = matrix(
        c(0.45, 0.45, 0.40, 0.40, 0.75, 0.75, 1.18, 0.63),
        nrow = 4
      ),
      comp = c(1, 1, 1, 1)
    ),
    options = McmcOptions(samples = 4)
  )

  dose_fun <- doseFunction(
    model,
    alpha0 = samples@data$alpha0,
    alpha1 = samples@data$alpha1,
    comp = samples@data$comp
  )
  dose_fun <- h_covr_detrace(dose_fun)
  dose_fun_env <- environment(dose_fun)

  expect_function(doseFunction, args = c("model", "..."), null.ok = FALSE)
  expect_function(dose_fun, args = c("x", "..."), null.ok = FALSE)

  # Body of `dose_fun` must be a `dose` method with `x`, `model` and `samples` args.
  dose_fun_body <- as.list(body(dose_fun))[[2]]
  expect_identical(as.character(dose_fun_body[[1]]), "dose")
  expect_subset(c("x", "model", "samples"), names(dose_fun_body))

  # Check that correct objects were assigned to `x` and `model` args of `dose`.
  expect_identical(as.character(dose_fun_body$x), "x")
  expect_identical(as.character(dose_fun_body$model), "model")

  # Objects that were assigned to `model` and `samples` args of `dose` method
  # must exist in the `dose_fun` environment.
  samples_obj_name <- as.character(dose_fun_body$samples)
  expect_subset(c("model", samples_obj_name), ls(envir = dose_fun_env))

  # The objects that were assigned to `model` and `samples` args of `dose` method
  # must be as expected.
  expect_identical(dose_fun_env$model, model)
  expect_identical(dose_fun_env[[samples_obj_name]], samples)
})

test_that("doseFunction-GeneralModel throws the error when valid params are not provided", {
  model <- h_get_logistic_log_normal()

  expect_error(
    doseFunction(model),
    "Assertion on .* failed: Must be a subset of \\{'alpha0','alpha1'\\}, not empty.$"
  )
  expect_error(
    doseFunction(model, wrong = 1, alpha1 = 2),
    "Assertion on .* failed: Must be a subset of \\{'alpha0','alpha1'\\}, but .* \\{'wrong'\\}.$"
  )
})

## ModelPseudo ----

test_that("doseFunction-ModelPseudo returns correct dose function", {
  model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(
    list(phi1 = 35, phi2 = 5),
    burnin = 10000,
    fixed = FALSE
  )
  dose_args <- c("x", "model", "samples")

  dose_fun <- doseFunction(model, phi1 = 35, phi2 = 5)
  dose_fun <- h_covr_detrace(dose_fun)

  dose_fun_dose_args <- as.character(body(dose_fun)[[2]][-1])
  dose_fun_env <- environment(dose_fun)

  expect_function(dose_fun, args = "x", nargs = 1, null.ok = FALSE)
  expect_equal(dose_fun_dose_args, dose_args)
  expect_subset(
    setdiff(dose_fun_dose_args, "x"),
    ls(envir = dose_fun_env)
  )
  expect_identical(dose_fun_env[["model"]], model)
  expect_identical(dose_fun_env[["samples"]], samples)
})

test_that("doseFunction-ModelPseudo throws the error when no params are provided", {
  model <- h_get_logistic_indep_beta()

  expect_error(
    doseFunction(model),
    "Assertion on .* failed: Must be of type 'character', not 'NULL'.$"
  )
})

## LogisticLogNormalGrouped ----

test_that("doseFunction-LogisticLogNormalGrouped works as expected", {
  model <- .DefaultLogisticLogNormalGrouped()

  dose_fun <- expect_silent(doseFunction(
    model,
    alpha0 = 1,
    delta0 = 0.5,
    alpha1 = 0.5,
    delta1 = -0.2
  ))
  dose_fun <- h_covr_detrace(dose_fun)

  expect_function(dose_fun, args = c("x", "..."), null.ok = FALSE)
  expect_error(dose_fun(1), "argument \"group\" is missing, with no default")
  result <- expect_silent(dose_fun(0.5, group = "mono"))
  expect_equal(result, 0.13534, tolerance = 1e-4)
})

# LogisticLogNormalOrdinal

test_that("doseFunction-LogisticLogNormalOrdinal works correctly", {
  raw <- list(alpha1 = 2, alpha2 = 1, beta = 0.5)
  samples <- h_as_samples(raw)
  model <- .DefaultLogisticLogNormalOrdinal()

  func <- doseFunction(
    model,
    alpha1 = samples@data$alpha1,
    beta = samples@data$beta,
    grade = 1L
  )
  for (p in seq(0.05, 0.95, 0.05)) {
    actual <- positive_number(func(p))
    expected <- exp((logit(p) - raw$alpha1) / raw$beta) * model@ref_dose
    expect_equal(actual, expected)
  }

  func <- doseFunction(
    model,
    alpha2 = samples@data$alpha2,
    beta = samples@data$beta,
    grade = 2L
  )
  for (p in seq(0.05, 0.95, 0.05)) {
    actual <- positive_number(func(p))
    expected <- exp((logit(p) - raw$alpha2) / raw$beta) * model@ref_dose
    expect_equal(actual, expected)
  }
})

test_that("doseFunction-LogisticLogNormalOrdinal fails gracefully with bad input", {
  ordinal_model <- .DefaultLogisticLogNormalOrdinal()
  ordinal_data <- .DefaultDataOrdinal()
  opts <- McmcOptions(
    rng_seed = 202515,
    rng_kind = "Mersenne-Twister",
    samples = 5,
    step = 2
  )
  samples <- mcmc(ordinal_data, ordinal_model, opts)

  expect_error(
    doseFunction(ordinal_model, grade = 1L),
    "Assertion on 'names\\(model_params\\)' failed: Must be of type 'character', not 'NULL'"
  )
  expect_error(
    doseFunction(
      ordinal_model,
      grade = .6,
      alpha1 = samples@data$alpha1,
      beta = samples@data$beta
    ),
    "Assertion on 'grade' failed: Must be of type 'integer', not 'double'"
  )
  expect_error(
    doseFunction(
      ordinal_model,
      grade = 2L,
      alpha1 = samples@data$alpha1,
      beta = samples@data$beta
    ),
    ".*Since grade = 2, a parameter named 'alpha2' must appear the call.*"
  )
})

# probFunction ----

## GeneralModel ----

test_that("probFunction-GeneralModel returns correct prob function", {
  model <- h_get_logistic_log_normal()
  samples <- Samples(
    list(alpha0 = 1, alpha1 = 2),
    options = McmcOptions(samples = 1)
  )

  prob_fun <- probFunction(model, alpha0 = 1, alpha1 = 2)
  prob_fun <- h_covr_detrace(prob_fun)
  prob_fun_env <- environment(prob_fun)

  expect_function(probFunction, args = c("model", "..."), null.ok = FALSE)
  expect_function(prob_fun, args = c("dose", "..."), null.ok = FALSE)

  # Body of `prob_fun` must be a `prob` method with `dose`, `model` and `samples` args.
  prob_fun_body <- as.list(body(prob_fun)[[2]])
  expect_identical(as.character(prob_fun_body[[1]]), "prob")
  expect_subset(c("dose", "model", "samples"), names(prob_fun_body))

  # Check that correct objects were assigned to `dose` and `model` args of `prob`.
  expect_identical(as.character(prob_fun_body$dose), "dose")
  expect_identical(as.character(prob_fun_body$model), "model")

  # Objects that were assigned to `model` and `samples` args of `prob` method
  # must exist in the `prob_fun` environment.
  samples_obj_name <- as.character(prob_fun_body$samples)
  expect_subset(c("model", samples_obj_name), ls(envir = prob_fun_env))

  # The objects that were assigned to `model` and `samples` args of `prob` method
  # must be as expected.
  expect_identical(prob_fun_env$model, model)
  expect_identical(prob_fun_env[[samples_obj_name]], samples)
})

test_that("probFunction-GeneralModel returns correct prob function for matrix param", {
  model <- h_get_logistic_log_normal_mix()
  samples <- Samples(
    list(
      alpha0 = matrix(
        c(-0.94, -0.94, -2.37, -2.37, -0.67, -0.67, -1.28, -1.08),
        nrow = 4
      ),
      alpha1 = matrix(
        c(0.45, 0.45, 0.40, 0.40, 0.75, 0.75, 1.18, 0.63),
        nrow = 4
      ),
      comp = c(1, 1, 1, 1)
    ),
    options = McmcOptions(samples = 4)
  )

  prob_fun <- probFunction(
    model,
    alpha0 = samples@data$alpha0,
    alpha1 = samples@data$alpha1,
    comp = samples@data$comp
  )
  prob_fun <- h_covr_detrace(prob_fun)
  prob_fun_env <- environment(prob_fun)

  expect_function(probFunction, args = c("model", "..."), null.ok = FALSE)
  expect_function(prob_fun, args = c("dose", "..."), null.ok = FALSE)

  # Body of `prob_fun` must be a `prob` method with `dose`, `model` and `samples` args.
  prob_fun_body <- as.list(body(prob_fun)[[2]])
  expect_identical(as.character(prob_fun_body[[1]]), "prob")
  expect_subset(c("dose", "model", "samples"), names(prob_fun_body))

  # Check that correct objects were assigned to `dose` and `model` args of `prob`.
  expect_identical(as.character(prob_fun_body$dose), "dose")
  expect_identical(as.character(prob_fun_body$model), "model")

  # Objects that were assigned to `model` and `samples` args of `prob` method
  # must exist in the `prob_fun` environment.
  samples_obj_name <- as.character(prob_fun_body$samples)
  expect_subset(c("model", samples_obj_name), ls(envir = prob_fun_env))

  # The objects that were assigned to `model` and `samples` args of `prob` method
  # must be as expected.
  expect_identical(prob_fun_env$model, model)
  expect_identical(prob_fun_env[[samples_obj_name]], samples)
})

test_that("probFunction-GeneralModel throws the error when valid params are not provided", {
  model <- h_get_logistic_log_normal()

  expect_error(
    probFunction(model),
    "Assertion on .* failed: Must be a subset of \\{'alpha0','alpha1'\\}, not empty.$"
  )
  expect_error(
    probFunction(model, wrong = 1, alpha1 = 2),
    "Assertion on .* failed: Must be a subset of \\{'alpha0','alpha1'\\}, but .* \\{'wrong'\\}.$"
  )
})

## ModelTox ----

test_that("probFunction-ModelTox returns correct prob function", {
  model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(
    list(phi1 = 35, phi2 = 5),
    burnin = 10000,
    fixed = FALSE
  )
  prob_args <- c("dose", "model", "samples")

  prob_fun <- probFunction(model, phi1 = 35, phi2 = 5)
  prob_fun <- h_covr_detrace(prob_fun)
  prob_fun_prob_args <- as.character(body(prob_fun)[[2]][-1])
  prob_fun_env <- environment(prob_fun)

  expect_function(prob_fun, args = "dose", nargs = 1, null.ok = FALSE)
  expect_equal(prob_fun_prob_args, prob_args)
  expect_subset(
    setdiff(prob_fun_prob_args, "dose"),
    ls(envir = prob_fun_env)
  )
  expect_identical(prob_fun_env[["model"]], model)
  expect_identical(prob_fun_env[["samples"]], samples)
})

test_that("probFunction-ModelTox throws the error when no params are provided", {
  model <- h_get_logistic_indep_beta()

  expect_error(
    probFunction(model),
    "Assertion on .* failed: Must be of type 'character', not 'NULL'.$"
  )
})

## LogisticLogNormalGrouped ----

test_that("probFunction-LogisticLogNormalGrouped works as expected", {
  model <- .DefaultLogisticLogNormalGrouped()

  prob_fun <- expect_silent(probFunction(
    model,
    alpha0 = 1,
    delta0 = 0.5,
    alpha1 = 0.5,
    delta1 = -0.2
  ))
  prob_fun <- h_covr_detrace(prob_fun)

  expect_function(prob_fun, args = c("dose", "..."), null.ok = FALSE)
  expect_error(prob_fun(1), "argument \"group\" is missing, with no default")
  result <- expect_silent(prob_fun(10, group = "mono"))
  expect_equal(result, 0.8958, tolerance = 1e-4)
})

## TwoDrugsCombo ----

test_that("probFunction-TwoDrugsCombo works as expected", {
  model <- h_get_two_drugs_combo()

  prob_fun <- expect_silent(probFunction(
    model,
    alpha0 = matrix(
      c(-2.5, -3.0),
      nrow = 1,
      dimnames = list(NULL, model@drug_names)
    ),
    alpha1 = matrix(
      c(1.0, 1.2),
      nrow = 1,
      dimnames = list(NULL, model@drug_names)
    ),
    eta = 0.3
  ))
  prob_fun <- h_covr_detrace(prob_fun)

  expect_function(prob_fun, args = c("dose", "..."), null.ok = FALSE)
  result <- expect_silent(prob_fun(c(drug1 = 20, drug2 = 40)))
  expect_true(is.numeric(result))
  expect_length(result, 1L)
})

# LogisticLogNormalOrdinal ----

test_that("probFunction-LogisticLogNormalOrdinal works correctly", {
  raw <- list(alpha1 = 2, alpha2 = 1, beta = 0.5)
  samples <- h_as_samples(raw)
  model <- .DefaultLogisticLogNormalOrdinal()

  func <- probFunction(
    model,
    alpha1 = samples@data$alpha1,
    beta = samples@data$beta,
    grade = 1L
  )
  for (d in .DefaultDataOrdinal()@doseGrid) {
    actual <- positive_number(func(d))
    expected <- plogis(raw$alpha1 + raw$beta * log(d / model@ref_dose))
    expect_equal(actual, expected)
  }

  func <- probFunction(
    model,
    alpha2 = samples@data$alpha2,
    beta = samples@data$beta,
    grade = 2L
  )
  for (d in .DefaultDataOrdinal()@doseGrid) {
    actual <- positive_number(func(d))
    expected <- plogis(raw$alpha2 + raw$beta * log(d / model@ref_dose))
    expect_equal(actual, expected)
  }
})

test_that("doseFunction-LogisticLogNormalOrdinal fails gracefully with bad input", {
  ordinal_model <- .DefaultLogisticLogNormalOrdinal()
  ordinal_data <- .DefaultDataOrdinal()
  opts <- McmcOptions(
    rng_seed = 202515,
    rng_kind = "Mersenne-Twister",
    samples = 5,
    step = 2
  )
  samples <- mcmc(ordinal_data, ordinal_model, opts)

  expect_error(
    doseFunction(ordinal_model, grade = 1L),
    "Assertion on 'names\\(model_params\\)' failed: Must be of type 'character', not 'NULL'"
  )
  expect_error(
    doseFunction(
      ordinal_model,
      grade = .6,
      alpha1 = samples@data$alpha1,
      beta = samples@data$beta
    ),
    "Assertion on 'grade' failed: Must be of type 'integer', not 'double'"
  )
  expect_error(
    doseFunction(
      ordinal_model,
      grade = 2L,
      alpha1 = samples@data$alpha1,
      beta = samples@data$beta
    ),
    ".*Since grade = 2, a parameter named 'alpha2' must appear the call.*"
  )
})


# efficacyFunction ----

## ModelEff ----

test_that("efficacyFunction-ModelEff returns correct efficacy function", {
  model <- h_get_eff_log_log()
  samples <- Samples(
    list(theta1 = -4.8, theta2 = 3.7),
    options = McmcOptions(samples = 1)
  )

  eff_fun <- efficacyFunction(model, theta1 = -4.8, theta2 = 3.7)
  eff_fun <- h_covr_detrace(eff_fun)
  prob_fun_env <- environment(eff_fun)

  expect_function(efficacyFunction, args = c("model", "..."), null.ok = FALSE)
  expect_function(eff_fun, args = "dose", nargs = 1, null.ok = FALSE)

  # Body of `eff_fun` must be a `efficacy` method with `dose`, `model` and `samples` args.
  eff_fun_body <- as.list(body(eff_fun)[[2]])
  expect_identical(as.character(eff_fun_body[[1]]), "efficacy")
  expect_subset(c("dose", "model", "samples"), names(eff_fun_body))

  # Check that correct objects were assigned to `dose` and `model` args of `efficacy`.
  expect_identical(as.character(eff_fun_body$dose), "dose")
  expect_identical(as.character(eff_fun_body$model), "model")

  # Objects that were assigned to `model` and `samples` args of `efficacy` method
  # must exist in the `eff_fun` environment.
  samples_obj_name <- as.character(eff_fun_body$samples)
  expect_subset(c("model", samples_obj_name), ls(envir = prob_fun_env))

  # The objects that were assigned to `model` and `samples` args of `efficacy` method
  # must be as expected.
  expect_identical(prob_fun_env$model, model)
  expect_identical(prob_fun_env[[samples_obj_name]], samples)
})

test_that("efficacyFunction-ModelEff throws the error when no params are provided", {
  model <- h_get_eff_log_log()

  expect_error(
    efficacyFunction(model),
    "Assertion on .* failed: Must be of type 'character', not 'NULL'.$"
  )
})

# dose ----

## LogisticNormal ----

test_that("dose-LogisticNormal works as expected", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.4, model, samples)
  expect_equal(result, c(0, 67.30876, 12.26265, 554.17921), tolerance = 1e-7)
})

test_that("dose-LogisticNormal works as expected for scalar samples", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.6), model, samples)
  expect_equal(result, c(27.86282, 31.581441), tolerance = 1e-7)
})

test_that("dose-LogisticNormal works as expected for vectors", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.4, 0.6), model, samples)
  expect_equal(result, c(29.12149, 30.06702), tolerance = 1e-7)
})

test_that("dose-LogisticNormal throws the error when x and samples lengths differ", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))
  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticLogNormal ----

test_that("dose-LogisticLogNormal works as expected", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.4, model, samples)
  expect_equal(result, c(0, 67.30876, 12.26265, 554.17921), tolerance = 1e-7)
})

test_that("dose-LogisticLogNormal works as expected for scalar samples", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(27.86282, 33.00809), tolerance = 1e-7)
})

test_that("dose-LogisticLogNormal works as expected for vectors", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.4, 0.75), model, samples)
  expect_equal(result, c(29.12149, 32.02261), tolerance = 1e-7)
})

test_that("dose-LogisticLogNormal throws the error when x is not valid", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticLogNormalSub ----

test_that("dose-LogisticLogNormalSub works as expected", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.4, model, samples)
  expect_equal(
    result,
    c(-Inf, 2.2972674, 0.5945349, 4.4054651),
    tolerance = 1e-7
  )
})

test_that("dose-LogisticLogNormalSub works as expected for scalar samples", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(1.41527, 1.58473), tolerance = 1e-6)
})

test_that("dose-LogisticLogNormalSub works as expected for vectors", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(1.415270, 1.531573), tolerance = 1e-6)
})

test_that("dose-LogisticLogNormalSub throws the error when x is not valid", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## ProbitLogNormal ----

test_that("dose-ProbitLogNormal works as expected", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.4, model, samples)
  expect_equal(result, c(0, 10.458421, 2.055942, 68.540727), tolerance = 1e-7)
})

test_that("dose-ProbitLogNormal works as expected for scalar samples", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(4.143915, 4.602138), tolerance = 1e-7)
})

test_that("dose-ProbitLogNormal works as expected for vectors", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(4.143915, 4.376719), tolerance = 1e-7)
})

test_that("dose-ProbitLogNormal throws the error when x is not valid", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## ProbitLogNormalRel ----

test_that("dose-ProbitLogNormalRel works as expected", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.4, model, samples)
  expect_equal(
    result,
    c(-Inf, 0.7466529, -2.5066942, 4.5066942),
    tolerance = 1e-7
  )
})

test_that("dose-ProbitLogNormalRel works as expected for scalar samples", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(-1.1048801, -0.8951199), tolerance = 1e-7)
})

test_that("dose-ProbitLogNormalRel works as expected for vectors", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(-1.1048801, -0.9955635), tolerance = 1e-7)
})

test_that("dose-ProbitLogNormalRel throws the error when x is not valid", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticLogNormalGrouped ----

test_that("dose-LogisticLogNormalGrouped works as expected", {
  model <- .DefaultLogisticLogNormalGrouped()
  samples <- h_as_samples(list(
    alpha0 = c(0.1, -1, 1, 2),
    delta0 = c(0, 1, -1, 0),
    alpha1 = c(0, 0.5, 1, -1),
    delta1 = c(1, 0, -0.9, 2)
  ))

  result_mono <- dose(0.5, model, samples, group = "mono")
  result_combo <- dose(0.5, model, samples, group = "combo")

  expect_equal(result_mono, c(0, 7.3891, 0.3679, 7.3891), tolerance = 1e-4)
  expect_equal(result_combo, c(0.9048, 1, 1, 0.1353), tolerance = 1e-4)
})

test_that("dose-LogisticLogNormalGrouped works as expected for scalar samples", {
  model <- .DefaultLogisticLogNormalGrouped()
  samples <- h_as_samples(list(
    alpha0 = 1,
    delta0 = -1,
    alpha1 = 1,
    delta1 = -0.5
  ))

  result <- dose(c(0.2, 0.8), model, samples, group = "combo")
  expect_equal(result, c(0.0625, 16), tolerance = 1e-4)
})

test_that("dose-LogisticLogNormalGrouped works as expected for vectors", {
  model <- .DefaultLogisticLogNormalGrouped()
  samples <- h_as_samples(list(
    alpha0 = c(1, 2),
    delta0 = c(0.5, -0.5),
    alpha1 = c(0.5, 1),
    delta1 = c(1, 0.2)
  ))

  result <- dose(c(0.4, 0.8), model, samples, group = c("mono", "combo"))
  expect_equal(result, c(0.0601, 0.9096), tolerance = 1e-4)
})

## LogisticKadane ----

test_that("dose-LogisticKadane works as expected", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2, 0.3), gamma = c(10, 40, 80)))

  result <- dose(0.2, model, samples)
  expect_equal(result, c(5.901396, 1, -305.087742), tolerance = 1e-7)
})

test_that("dose-LogisticKadane works as expected for scalar samples", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = 0.15, gamma = 50))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(43.3589, 124.2571), tolerance = 1e-7)
})

test_that("dose-LogisticKadane works as expected for vectors", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2), gamma = c(10, 40)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(9.159179, 129.460259), tolerance = 1e-7)
})

test_that("dose-LogisticKadane throws the error when x is not valid", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2), gamma = c(10, 40)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticKadaneBetaGamma ----

test_that("dose-LogisticKadaneBetaGamma works as expected", {
  model <- h_get_logistic_kadane_beta_gam()
  samples <- h_as_samples(
    list(rho0 = c(0.05, 0.1, 0.15), gamma = c(3, 7, 10))
  )

  result <- dose(0.2, model, samples)
  expect_equal(result, c(2.228955, 4.205052, 3.925453), tolerance = 1e-7)
})

test_that("dose-LogisticKadaneBetaGamma works as expected for scalar samples", {
  model <- h_get_logistic_kadane_beta_gam()
  samples <- h_as_samples(list(rho0 = 0.15, gamma = 50))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(50, 145.4914), tolerance = 1e-6)
})

test_that("dose-LogisticKadaneBetaGamma works as expected for vectors", {
  model <- h_get_logistic_kadane_beta_gam()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2), gamma = c(10, 40)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(10, 165.7593), tolerance = 1e-7)
})

test_that("dose-LogisticKadaneBetaGamma throws the error when x is not valid", {
  model <- h_get_logistic_kadane_beta_gam()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2), gamma = c(10, 40)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticNormalMixture ----

test_that("dose-LogisticNormalMixture works as expected", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.2, model, samples)
  expect_equal(result, c(0, 1.6487213, 0.1839397, 59.1124488), tolerance = 1e-7)
})

test_that("dose-LogisticNormalMixture works as expected for scalar samples", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(1.114513, 1.320324), tolerance = 1e-6)
})

test_that("dose-LogisticNormalMixture works as expected for vectors", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(1.114513, 1.251972), tolerance = 1e-6)
})

test_that("dose-LogisticNormalMixture throws the error when x is not valid", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticNormalFixedMixture ----

test_that("dose-LogisticNormalFixedMixture works as expected", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- dose(0.2, model, samples)
  expect_equal(result, c(0, 41.218032, 4.598493, 1477.811220), tolerance = 1e-7)
})

test_that("dose-LogisticNormalFixedMixture works as expected for scalar samples", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(27.86282, 33.00809), tolerance = 1e-7)
})

test_that("dose-LogisticNormalFixedMixture works as expected for vectors", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(27.86282, 31.29929), tolerance = 1e-7)
})

test_that("dose-LogisticNormalFixedMixture throws the error when x is not valid", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticLogNormalMixture ----

test_that("dose-LogisticLogNormalMixture is not implemented", {
  model <- h_get_logistic_log_normal_mix()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))
  expect_error(
    dose(2, model, samples),
    "not implemented"
  )
})

## DualEndpoint ----

test_that("dose-DualEndpoint works as expected", {
  model <- h_get_dual_endpoint()
  model_log_dose <- h_get_dual_endpoint(use_log_dose = TRUE)
  betaZ <- matrix(c(0.4, -0.2, 0.5, 0.9, -1.3, 0.1, 0.24, -1.03), ncol = 2) # nolintr
  samples <- h_as_samples(list(betaZ = betaZ))

  result <- dose(0.2, model, samples)
  result_log_dose <- dose(0.2, model_log_dose, samples)
  expect_false(identical(result, result_log_dose))
  expect_equal(
    result,
    c(1.910187, -12.832425, -11.180177, 3.381789),
    tolerance = 1e-7
  )
  expect_equal(
    result_log_dose,
    c(5.197825875, 0.003269673, 0.007469395, 10.848660131),
    tolerance = 1e-7
  )
})

test_that("dose-DualEndpoint works as expected for scalar samples", {
  model <- h_get_dual_endpoint()
  model_log_dose <- h_get_dual_endpoint(use_log_dose = TRUE)
  samples <- h_as_samples(list(betaZ = matrix(c(0.4, -0.2), ncol = 2)))

  result <- dose(c(0.3, 0.7), model, samples)
  result_log_dose <- dose(c(0.3, 0.7), model_log_dose, samples)
  expect_false(identical(result, result_log_dose))
  expect_equal(result, c(9.244005, -1.244005), tolerance = 1e-7)
  expect_equal(result_log_dose, c(203.394968, 1.073736), tolerance = 1e-7)
})

test_that("dose-DualEndpoint works as expected for vectors", {
  model <- h_get_dual_endpoint()
  model_log_dose <- h_get_dual_endpoint(use_log_dose = TRUE)
  samples <- h_as_samples(list(
    betaZ = matrix(c(0.4, -0.2, 0.5, 0.9), ncol = 2)
  ))

  result <- dose(c(0.3, 0.7), model, samples)
  result_log_dose <- dose(c(0.3, 0.7), model_log_dose, samples)
  expect_false(identical(result, result_log_dose))
  expect_equal(result, c(-3.697602, 1.609779), tolerance = 1e-7)
  expect_equal(result_log_dose, c(0.3148516, 4.4728985), tolerance = 1e-7)
})

test_that("dose-DualEndpoint throws the error when x is not valid", {
  model <- h_get_dual_endpoint()
  samples <- h_as_samples(list(
    betaZ = matrix(c(0.4, -0.2, 0.5, 0.9), ncol = 2)
  ))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticIndepBeta ----

test_that("dose-LogisticIndepBeta works as expected", {
  dlt_model_emptydat <- h_get_logistic_indep_beta(emptydata = TRUE)
  dlt_model <- h_get_logistic_indep_beta(emptydata = FALSE)
  samples <- h_as_samples(
    list(
      phi1 = seq(from = -1.96, to = 1.96, length = 5),
      phi2 = seq(from = -1.96, to = 1.96, length = 5)
    )
  )

  result_emptydat <- dose(0.45, dlt_model_emptydat, samples)
  result <- dose(0.45, dlt_model, samples)
  result_expected <- c(0.4075397, 0.4514756, 0, 0.2997621, 0.3320788)
  expect_equal(result_emptydat, result_expected, tolerance = 1e-7)
  expect_equal(result, result_expected, tolerance = 1e-7)
})

test_that("dose-LogisticIndepBeta works as expected for scalar samples", {
  dlt_model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(list(phi1 = -1, phi2 = 1))

  result <- dose(c(0.45, 0.7), dlt_model, samples)
  expect_equal(result, c(2.224049, 6.342658), tolerance = 1e-7)
})

test_that("dose-LogisticIndepBeta works as expected for vectors", {
  dlt_model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(list(phi1 = c(-1, 0.5), phi2 = c(1, 0.6)))

  result <- dose(c(0.45, 0.7), dlt_model, samples)
  expect_equal(result, c(2.224049, 1.783950), tolerance = 1e-6)
})

test_that("dose-LogisticIndepBeta throws the error when x is not valid", {
  dlt_model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(list(phi1 = c(-1, 0.5), phi2 = c(1, 0.6)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), dlt_model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, dlt_model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, dlt_model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticIndepBeta-noSamples ----

test_that("dose-LogisticIndepBeta-noSamples works as expected", {
  dlt_model_emptydat <- h_get_logistic_indep_beta(emptydata = TRUE)
  dlt_model <- h_get_logistic_indep_beta(emptydata = FALSE)

  result_emptydat <- dose(c(0.45, 0.55), dlt_model_emptydat)
  result <- dose(c(0.45, 0.55), dlt_model)
  expect_equal(result_emptydat, c(68.96623, 182.55643), tolerance = 1e-7)
  expect_equal(result, c(75.82941, 108.33195), tolerance = 1e-7)
})

test_that("dose-LogisticIndepBeta-noSamples throws the error when x is not valid", {
  dlt_model <- h_get_logistic_indep_beta()
  expect_error(
    dose(-2, dlt_model),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## OneParLogNormalPrior ----

test_that("dose-OneParLogNormalPrior works as expected", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = c(0, 0.5, 1, 2)))

  result <- dose(0.4, model, samples)
  expect_equal(
    result,
    c(5.125000, 7.512509, 9.440417, 11.771394),
    tolerance = 1e-7
  )
})

test_that("dose-OneParLogNormalPrior works as expected for scalar samples", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = 1))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(8.454708, 11.684171), tolerance = 1e-7)
})

test_that("dose-OneParLogNormalPrior works as expected for vectors", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = c(1, 2)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(8.454708, 12), tolerance = 1e-7)
})

test_that("dose-OneParLogNormalPrior throws the error when x is not valid", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = c(1, 2)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## OneParExpPrior ----

test_that("dose-OneParExpPrior works as expected", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = c(0.001, 0.5, 1, 2)))

  result <- dose(0.4, model, samples)
  expect_equal(result, c(1, 1.825000, 5.125000, 8.321264), tolerance = 1e-7)
})

test_that("dose-OneParExpPrior works as expected for scalar samples", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = 1))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(3.75, 9.25), tolerance = 1e-7)
})

test_that("dose-OneParExpPrior works as expected for vectors", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = c(1, 2)))

  result <- dose(c(0.3, 0.7), model, samples)
  expect_equal(result, c(3.75, 11.12908), tolerance = 1e-6)
})

test_that("dose-OneParExpPrior throws the error when x is not valid", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = c(1, 2)))

  expect_error(
    dose(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'x' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    dose(2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(-2, model, samples),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
})

## LogisticLogNormalOrdinal ----

test_that("dose-LogisticLogNormalOrdinal works correctly", {
  model <- .DefaultLogisticLogNormalOrdinal()
  ordinal_data <- .DefaultDataOrdinal()

  opts <- McmcOptions(
    rng_seed = 202515,
    rng_kind = "Mersenne-Twister",
    samples = 5,
    step = 2
  )
  samples <- mcmc(ordinal_data, model, opts)
  prob_list <- c(
    seq(0.01, 0.04, 0.01),
    seq(0.05, 0.95, 0.05),
    seq(0.96, 0.99, 0.01)
  )
  for (prob in prob_list) {
    expected <- lapply(
      1:max(ordinal_data@yCategories),
      function(g) {
        # Manually construct dose estimates
        alpha <- samples@data[[paste0("alpha", g)]]
        beta <- samples@data[["beta"]]
        ref_dose <- as.numeric(model@ref_dose)
        exp((logit(prob) - alpha) / beta) * ref_dose
      }
    )
    for (g in 1L:max(ordinal_data@yCategories)) {
      expect_equal(dose(!!prob, model, samples, grade = !!g), expected[[g]])
    }
  }
})

test_that("dose-LogisticLogNormalOrdinal fails gracefully with bad input", {
  model <- .DefaultLogisticLogNormalOrdinal()
  ordinal_data <- .DefaultDataOrdinal()
  opts <- .DefaultMcmcOptions()
  samples <- mcmc(ordinal_data, model, opts)

  expect_error(
    dose(-1, model, samples, grade = 1L),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )
  expect_error(
    dose(3, model, samples, grade = 1L),
    "Assertion on 'x' failed: Probability must be within \\[0, 1\\] bounds but it is not."
  )

  expect_error(
    dose(0.25, model, samples, grade = -1L),
    "Assertion on 'grade' failed: Element 1 is not >= 1."
  )
  expect_error(
    dose(0.25, model, samples, grade = 3L),
    "Assertion on 'grade' failed: Element 1 is not <= 2."
  )
  expect_error(
    dose(0.25, model, samples, grade = 2),
    "Assertion on 'grade' failed: Must be of type 'integer', not 'double'."
  )
})


# prob ---

## LogisticLogNormalOrdinal ----

test_that("prob-LogisticNormal works as expected", {
  model <- .DefaultLogisticLogNormalOrdinal()
  ordinal_data <- .DefaultDataOrdinal()

  opts <- McmcOptions(
    rng_seed = 374610,
    rng_kind = "Mersenne-Twister",
    samples = 5,
    step = 2
  )
  samples <- mcmc(ordinal_data, model, opts)
  for (dose in ordinal_data@doseGrid) {
    expected <- lapply(
      1:max(ordinal_data@yCategories),
      function(g) {
        # Manually construct toxicity probabilities
        alpha <- samples@data[[paste0("alpha", g)]]
        beta <- samples@data[["beta"]]
        z <- exp(alpha + beta * log(dose / model@ref_dose))
        expected <- z / (1 + z)
      }
    )
    # Compare actual with expected probabilities: cumulative
    for (g in 1L:max(ordinal_data@yCategories)) {
      expect_equal(prob(!!dose, model, samples, grade = !!g), expected[[g]])
    }
    # Compare actual with expected probabilities: grade-specific
    for (g in 1L:(max(ordinal_data@yCategories))) {
      if (g == max(ordinal_data@yCategories)) {
        expect_equal(
          prob(!!dose, model, samples, grade = !!g, cumulative = FALSE),
          expected[[g]]
        )
      } else {
        expect_equal(
          prob(!!dose, model, samples, grade = !!g, cumulative = FALSE),
          expected[[g]] - expected[[g + 1]]
        )
      }
    }
    # Multiple grades
    names(expected) <- as.character(1:max(ordinal_data@yCategories))
    expect_equal(prob(!!dose, model, samples, grade = 1L:2L), expected)
  }
})

test_that("prob-numeric-LogisticLogNormalOrdinal fails gracefully with bad input", {
  model <- .DefaultLogisticLogNormalOrdinal()
  ordinal_data <- .DefaultDataOrdinal()

  opts <- McmcOptions(
    rng_seed = 374610,
    rng_kind = "Mersenne-Twister",
    samples = 5,
    step = 2
  )
  samples <- mcmc(ordinal_data, model, opts)

  expect_error(prob(-3, model, samples, 1), "Element 1 is not >= 0.")
  expect_error(
    prob(1, model, samples, 1),
    "Assertion on 'grade' failed: Must be of type 'integer', not 'double'."
  )
  expect_error(
    prob(1, model, samples, -1L),
    "Assertion on 'grade' failed: Element 1 is not >= 0."
  )
  expect_error(
    prob(1, model, samples, grade = 1L, cumulative = "bad"),
    "Assertion on 'cumulative' failed: Must be of type 'logical flag', not 'character'."
  )
  expect_error(
    prob(1, model, samples, grade = 1L, cumulative = c(TRUE, FALSE)),
    "Assertion on 'cumulative' failed: Must have length 1."
  )
})

## LogisticNormal ----

test_that("prob-LogisticNormal works as expected", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(60, model, samples)
  expect_equal(
    result,
    c(0.5, 0.3462969, 0.7653650, 0.8602873),
    tolerance = 1e-7
  )
})

test_that("prob-LogisticNormal works as expected for scalar samples", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- prob(c(20, 60), model, samples)
  expect_equal(result, c(0.01532378, 0.99891297), tolerance = 1e-7)
})

test_that("prob-LogisticNormal works as expected for vectors", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- prob(c(20, 60), model, samples)
  expect_equal(result, c(0.01532378, 0.99966650), tolerance = 1e-7)
})

test_that("prob-LogisticNormal throws the error when dose is not valid", {
  model <- h_get_logistic_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticLogNormal ----

test_that("prob-LogisticLogNormal works as expected", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(60, model, samples)
  expect_equal(
    result,
    c(0.5, 0.3462969, 0.7653650, 0.8602873),
    tolerance = 1e-7
  )
})

test_that("prob-LogisticLogNormal works as expected for scalar samples", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- prob(c(26, 35), model, samples)
  expect_equal(result, c(0.1766422, 0.8074073), tolerance = 1e-7)
})

test_that("prob-LogisticLogNormal works as expected for vectors", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- prob(c(26, 35), model, samples)
  expect_equal(result, c(0.1766422, 0.8886055), tolerance = 1e-7)
})

test_that("prob-LogisticLogNormal throws the error when dose is not valid", {
  model <- h_get_logistic_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticLogNormalSub ----

test_that("prob-LogisticLogNormalSub works as expected", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(4, model, samples)
  expect_equal(result, c(0.5, 0.9525741, 0.9525741, 0.5), tolerance = 1e-7)
})

test_that("prob-LogisticLogNormalSub works as expected for scalar samples", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(alpha0 = 2, alpha1 = 0.5))

  result <- prob(c(3, 7), model, samples)
  expect_equal(result, c(0.9241418, 0.9890131), tolerance = 1e-7)
})

test_that("prob-LogisticLogNormalSub works as expected for vectors", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(alpha0 = c(-3, -5), alpha1 = c(2, 4)))

  result <- prob(c(3, 5), model, samples)
  expect_equal(result, c(0.2689414, 0.9990889), tolerance = 1e-7)
})

test_that("prob-LogisticLogNormalSub throws the error when dose is not valid", {
  model <- h_get_logistic_log_normal_sub()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## ProbitLogNormal ----

test_that("prob-ProbitLogNormal works as expected", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(4, model, samples)
  expect_equal(
    result,
    c(0.5, 0.01479359, 0.65990847, 0.99517026),
    tolerance = 1e-7
  )
})

test_that("prob-ProbitLogNormal works as expected for scalar samples", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(alpha0 = 2, alpha1 = 0.5))

  result <- prob(c(4, 10), model, samples)
  expect_equal(result, c(0.9560059, 0.9847775), tolerance = 1e-7)
})

test_that("prob-ProbitLogNormal works as expected for vectors", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 3), alpha1 = c(10, 7)))

  result <- prob(c(4, 5), model, samples)
  expect_equal(result, c(0.1900080, 0.6727423), tolerance = 1e-7)
})

test_that("prob-ProbitLogNormal throws the error when dose is not valid", {
  model <- h_get_probit_log_normal()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## ProbitLogNormalRel ----

test_that("prob-ProbitLogNormalRel works as expected", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(4, model, samples)
  expect_equal(result, c(0.5, 0.9986501, 0.9986501, 0.5), tolerance = 1e-7)
})

test_that("prob-ProbitLogNormalRel works as expected for scalar samples", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(alpha0 = 2, alpha1 = -0.5))

  result <- prob(c(2, 2.5), model, samples)
  expect_equal(result, c(0.9331928, 0.9154343), tolerance = 1e-7)
})

test_that("prob-ProbitLogNormalRel works as expected for vectors", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(alpha0 = c(-10, -9), alpha1 = c(10, 8)))

  result <- prob(c(2, 2.5), model, samples)
  expect_equal(result, c(0.5, 0.8413447), tolerance = 1e-7)
})

test_that("prob-ProbitLogNormalRel throws the error when dose is not valid", {
  model <- h_get_probit_log_normal_rel()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticLogNormalGrouped ----

test_that("prob-LogisticLogNormalGrouped works as expected", {
  model <- .DefaultLogisticLogNormalGrouped()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    delta0 = c(0, 1, -1, 0),
    alpha1 = c(0, 0.5, 1, -1),
    delta1 = c(1, 0, -1, 2)
  ))

  result <- prob(10, model, samples, group = "mono")
  expect_equal(result, c(0.5, 0.5378, 0.9645, 0.4249), tolerance = 1e-4)
})

test_that("prob-LogisticLogNormalGrouped works as expected for scalar samples", {
  model <- .DefaultLogisticLogNormalGrouped()
  samples <- h_as_samples(list(
    alpha0 = 1,
    delta0 = -1,
    alpha1 = 1,
    delta1 = -0.5
  ))

  result <- prob(c(1, 30), model, samples, group = "combo")
  expect_equal(result, c(0.5, 0.8456), tolerance = 1e-4)
})

test_that("prob-LogisticLogNormalGrouped works as expected for vectors", {
  model <- .DefaultLogisticLogNormalGrouped()
  samples <- h_as_samples(list(
    alpha0 = c(1, 2),
    delta0 = c(0.5, -0.5),
    alpha1 = c(0, 1),
    delta1 = c(1, 0.2)
  ))

  result <- prob(c(1, 30), model, samples, group = c("mono", "combo"))
  expect_equal(result, c(0.7311, 0.9962), tolerance = 1e-4)
})

## TwoDrugsCombo ----

test_that("prob-TwoDrugsCombo works as expected", {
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

  dose <- c(drug1 = 20, drug2 = 40)
  p1 <- plogis(
    samples@data$alpha0[, 1] +
      samples@data$alpha1[, 1] * log(dose[1] / model@ref_dose[1])
  )
  p2 <- plogis(
    samples@data$alpha0[, 2] +
      samples@data$alpha1[, 2] * log(dose[2] / model@ref_dose[2])
  )
  p0 <- p1 + p2 - p1 * p2
  expected_odds <- (p0 / (1 - p0)) *
    exp(samples@data$eta * prod(dose / model@ref_dose))
  expected <- expected_odds / (1 + expected_odds)

  result <- prob(dose, model, samples)
  expect_equal(result, expected, tolerance = 1e-7)
})

test_that("prob-TwoDrugsCombo works as expected for multiple dose combinations", {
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
  doses <- rbind(
    c(drug1 = 10, drug2 = 20),
    c(drug1 = 30, drug2 = 40)
  )

  result <- prob(doses, model, samples)
  expect_equal(dim(result), c(2L, 2L))
  expect_true(all(result >= 0 & result <= 1))
})

test_that("h_prob_two_drugs_combo_single_samples extracts drug-specific samples", {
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

  drug1_samples <- h_prob_two_drugs_combo_single_samples(samples, model, 1L)
  drug2_samples <- h_prob_two_drugs_combo_single_samples(samples, model, 2L)

  expect_s4_class(drug1_samples, "Samples")
  expect_named(drug1_samples@data, c("alpha0", "alpha1"))
  expect_equal(drug1_samples@data$alpha0, samples@data$alpha0[, 1])
  expect_equal(drug1_samples@data$alpha1, samples@data$alpha1[, 1])
  expect_equal(drug2_samples@data$alpha0, samples@data$alpha0[, 2])
  expect_equal(drug2_samples@data$alpha1, samples@data$alpha1[, 2])
  expect_equal(size(drug1_samples), size(samples))
})

test_that("h_prob_two_drugs_combo_normalized_dose follows single-agent models", {
  log_model <- h_get_two_drugs_combo()
  raw_model <- h_get_two_drugs_combo_no_alpha_no_ref()
  sub_model <- h_get_two_drugs_combo_sub()
  dose <- c(10, 20)

  expect_equal(
    h_prob_two_drugs_combo_normalized_dose(dose, log_model@single_models[[1]]),
    dose / log_model@ref_dose[1]
  )
  expect_equal(
    h_prob_two_drugs_combo_normalized_dose(dose, raw_model@single_models[[1]]),
    dose
  )
  expect_equal(
    h_prob_two_drugs_combo_normalized_dose(dose, sub_model@single_models[[1]]),
    dose - sub_model@ref_dose[1]
  )
})

test_that("prob-TwoDrugsCombo uses single-agent probabilities and dose normalizations", {
  model <- h_get_two_drugs_combo_sub()
  samples <- h_as_samples(list(
    alpha0 = matrix(
      c(-2.0, -3.0, -2.5, -3.5),
      nrow = 2L,
      byrow = TRUE,
      dimnames = list(NULL, model@drug_names)
    ),
    alpha1 = matrix(
      c(0.02, 0.03, 0.04, 0.05),
      nrow = 2L,
      byrow = TRUE,
      dimnames = list(NULL, model@drug_names)
    ),
    eta = c(0.1, 0.2)
  ))
  dose <- c(drug1 = 12, drug2 = 25)
  drug1_samples <- h_as_samples(list(
    alpha0 = samples@data$alpha0[, 1],
    alpha1 = samples@data$alpha1[, 1]
  ))
  drug2_samples <- h_as_samples(list(
    alpha0 = samples@data$alpha0[, 2],
    alpha1 = samples@data$alpha1[, 2]
  ))

  p1 <- prob(
    rep(dose[1], size(samples)),
    model@single_models[[1]],
    drug1_samples
  )
  p2 <- prob(
    rep(dose[2], size(samples)),
    model@single_models[[2]],
    drug2_samples
  )
  p0 <- p1 + p2 - p1 * p2
  interaction <- (unname(dose[1]) - model@ref_dose[1]) *
    (unname(dose[2]) - model@ref_dose[2])
  expected_odds <- (p0 / (1 - p0)) * exp(samples@data$eta * interaction)
  expected <- expected_odds / (1 + expected_odds)

  expect_equal(prob(dose, model, samples), unname(expected), tolerance = 1e-7)
})

test_that("prob-TwoDrugsCombo preserves non-logit single-agent links", {
  model <- TwoDrugsCombo(
    single_models = list(
      drug1 = ProbitLogNormal(
        mean = c(-0.85, 1),
        cov = diag(2),
        ref_dose = 10
      ),
      drug2 = ProbitLogNormal(
        mean = c(-0.7, 0.8),
        cov = diag(2),
        ref_dose = 20
      )
    ),
    gamma = 0,
    tau = 1
  )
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
  dose <- c(drug1 = 20, drug2 = 40)

  result <- prob(dose, model, samples)
  old_logit_p1 <- plogis(
    samples@data$alpha0[, 1] +
      samples@data$alpha1[, 1] * log(dose[1] / model@ref_dose[1])
  )
  expected_p1 <- pnorm(
    samples@data$alpha0[, 1] +
      samples@data$alpha1[, 1] * log(dose[1] / model@ref_dose[1])
  )

  expect_false(isTRUE(all.equal(old_logit_p1, expected_p1)))
  expect_equal(
    result,
    {
      p2 <- pnorm(
        samples@data$alpha0[, 2] +
          samples@data$alpha1[, 2] * log(dose[2] / model@ref_dose[2])
      )
      p0 <- expected_p1 + p2 - expected_p1 * p2
      expected_odds <- (p0 / (1 - p0)) *
        exp(samples@data$eta * prod(dose / model@ref_dose))
      expected_odds / (1 + expected_odds)
    },
    tolerance = 1e-7
  )
})

test_that("fit-TwoDrugsCombo works as expected", {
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
  points <- rbind(c(drug1 = 10, drug2 = 20), c(drug1 = 20, drug2 = 40))

  result <- fit(samples, model, data, points = points, middle = mean)

  expect_named(result, c("drug1", "drug2", "middle", "lower", "upper"))
  expect_equal(nrow(result), 2L)
  expect_true(all(result$middle >= 0 & result$middle <= 1))
})

## LogisticKadane ----

test_that("prob-LogisticKadane works as expected", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2, 0.3), gamma = c(10, 40, 80)))

  result <- prob(4, model, samples)
  expect_equal(result, c(0.1543506, 0.2084767, 0.3011106), tolerance = 1e-6)
})

test_that("prob-LogisticKadane works as expected for scalar samples", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = 0.15, gamma = 30))

  result <- prob(c(2, 15), model, samples)
  expect_equal(result, c(0.1545688, 0.2245944), tolerance = 1e-6)
})

test_that("prob-LogisticKadane works as expected for vectors", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = c(0.15, 0.3), gamma = c(30, 20)))

  result <- prob(c(2, 15), model, samples)
  expect_equal(result, c(0.1545688, 0.3219568), tolerance = 1e-7)
})

test_that("prob-LogisticKadane throws the error when dose is not valid", {
  model <- h_get_logistic_kadane()
  samples <- h_as_samples(list(rho0 = c(0.1, 0.2), gamma = c(10, 40)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticNormalMixture ----

test_that("prob-LogisticNormalMixture works as expected", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(60, model, samples)
  expect_equal(
    result,
    c(0.5, 0.9969888, 0.9878859, 0.1976262),
    tolerance = 1e-7
  )
})

test_that("prob-LogisticNormalMixture works as expected for scalar samples", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- prob(c(1, 1.5), model, samples)
  expect_equal(result, c(0.1265878, 0.8931358), tolerance = 1e-7)
})

test_that("prob-LogisticNormalMixture works as expected for vectors", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- prob(c(1, 1.5), model, samples)
  expect_equal(result, c(0.1265878, 0.9445642), tolerance = 1e-7)
})

test_that("prob-LogisticNormalMixture throws the error when dose is not valid", {
  model <- h_get_logistic_normal_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticNormalFixedMixture ----

test_that("prob-LogisticNormalFixedMixture works as expected", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(
    alpha0 = c(0, -1, 1, 2),
    alpha1 = c(0, 2, 1, -1)
  ))

  result <- prob(60, model, samples)
  expect_equal(
    result,
    c(0.5, 0.3462969, 0.7653650, 0.8602873),
    tolerance = 1e-7
  )
})

test_that("prob-LogisticNormalFixedMixture works as expected for scalar samples", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(alpha0 = 5, alpha1 = 10))

  result <- prob(c(30, 45), model, samples)
  expect_equal(result, c(0.4729623, 0.9810421), tolerance = 1e-7)
})

test_that("prob-LogisticNormalFixedMixture works as expected for vectors", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  result <- prob(c(30, 45), model, samples)
  expect_equal(result, c(0.4729623, 0.9921630), tolerance = 1e-7)
})

test_that("prob-LogisticNormalFixedMixture throws the error when dose is not valid", {
  model <- h_get_logistic_normal_fixed_mix()
  samples <- h_as_samples(list(alpha0 = c(5, 6), alpha1 = c(10, 11)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticLogNormalMixture ----

test_that("prob-LogisticLogNormalMixture works as expected", {
  model <- h_get_logistic_log_normal_mix()
  samples <- h_as_samples(
    list(
      alpha0 = matrix(
        c(-0.93, -0.67, -0.94, -0.67, -2.37, -1.28, -2.37, -1.08),
        ncol = 2,
        byrow = TRUE
      ),
      alpha1 = matrix(
        c(0.45, 0.75, 0.45, 0.75, 0.4, 1.18, 0.4, 0.63),
        ncol = 2,
        byrow = TRUE
      ),
      comp = c(1, 1, 1, 1)
    )
  )

  result <- prob(60, model, samples)
  expect_equal(
    result,
    c(0.6748043, 0.6726061, 0.2901927, 0.2901927),
    tolerance = 1e-7
  )
})

test_that("prob-LogisticLogNormalMixture works as expected for single samples", {
  model <- h_get_logistic_log_normal_mix()
  samples <- h_as_samples(
    list(
      alpha0 = matrix(c(-0.93, -0.67), ncol = 2),
      alpha1 = matrix(c(0.45, 0.75), ncol = 2),
      comp = 1
    )
  )
  result <- prob(c(1, 1.5), model, samples)
  expect_equal(result, c(0.2474127, 0.2829247), tolerance = 1e-7)
})

test_that("prob-LogisticLogNormalMixture works as expected for vectorized dose-samples", {
  model <- h_get_logistic_log_normal_mix()
  samples <- h_as_samples(
    list(
      alpha0 = matrix(
        c(-0.93, -0.67, -0.94, -0.67, -2.37, -1.28, -2.37, -1.08),
        ncol = 2,
        byrow = TRUE
      ),
      alpha1 = matrix(
        c(0.45, 0.75, 0.45, 0.75, 0.4, 1.18, 0.4, 0.63),
        ncol = 2,
        byrow = TRUE
      ),
      comp = c(1, 1, 1, 1)
    )
  )
  result <- prob(c(1, 1.5, 3, 6), model, samples)
  expect_equal(
    result,
    c(0.2474127, 0.2809003, 0.1098043, 0.1399769),
    tolerance = 1e-6
  )
})

test_that("prob-LogisticLogNormalMixture throws the error when dose is not valid", {
  model <- h_get_logistic_log_normal_mix()
  samples <- h_as_samples(
    list(
      alpha0 = matrix(
        c(-0.93, -0.67, -0.94, -0.67, -2.37, -1.28, -2.37, -1.08),
        ncol = 2,
        byrow = TRUE
      ),
      alpha1 = matrix(
        c(0.45, 0.75, 0.45, 0.75, 0.4, 1.18, 0.4, 0.63),
        ncol = 2,
        byrow = TRUE
      ),
      comp = c(1, 1, 1, 1)
    )
  )

  expect_error(
    prob(c(40, 50), model, samples),
    "Assertion on 'dose' failed: x is of length 2 which is not allowed; the allowed lengths are: 1 or 4."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## DualEndpoint ----

test_that("prob-DualEndpoint works as expected", {
  model <- h_get_dual_endpoint()
  model_log_dose <- h_get_dual_endpoint(use_log_dose = TRUE)
  betaZ <- matrix(c(0.4, -0.6, 0.5, 0.09, -0.3, 0.1, 0.24, -1.03), ncol = 2) # nolintr
  samples <- h_as_samples(list(betaZ = betaZ))

  result <- prob(5, model, samples)
  result_log_dose <- prob(5, model_log_dose, samples)
  expect_false(identical(result, result_log_dose))
  expect_equal(
    result,
    c(0.363169349, 0.363169349, 0.864333939, 0.006477572),
    tolerance = 1e-7
  )
  expect_equal(
    result_log_dose,
    c(0.5497829, 0.3055966, 0.7642097, 0.1966136),
    tolerance = 1e-7
  )
})

test_that("prob-DualEndpoint works as expected for scalar samples", {
  model <- h_get_dual_endpoint()
  model_log_dose <- h_get_dual_endpoint(use_log_dose = TRUE)
  samples <- h_as_samples(list(betaZ = matrix(c(0.4, -0.6), ncol = 2)))

  result <- prob(c(5, 8), model, samples)
  result_log_dose <- prob(c(5, 8), model_log_dose, samples)
  expect_false(identical(result, result_log_dose))
  expect_equal(result, c(0.13566606, 0.02275013), tolerance = 1e-7)
  expect_equal(result_log_dose, c(0.4404713, 0.3329519), tolerance = 1e-7)
})

test_that("prob-DualEndpoint works as expected for vectorized dose-samples", {
  model <- h_get_dual_endpoint()
  model_log_dose <- h_get_dual_endpoint(use_log_dose = TRUE)
  samples <- h_as_samples(list(
    betaZ = matrix(c(0.4, -0.2, 0.5, 0.9), ncol = 2)
  ))

  result <- prob(c(5, 8), model, samples)
  result_log_dose <- prob(c(5, 8), model_log_dose, samples)
  expect_false(identical(result, result_log_dose))
  expect_equal(result, c(0.9505285, 0.9996631), tolerance = 1e-7)
  expect_equal(result_log_dose, c(0.8045939, 0.8526035), tolerance = 1e-7)
})

test_that("prob-DualEndpoint throws the error when dose is not valid", {
  model <- h_get_dual_endpoint()
  samples <- h_as_samples(list(
    betaZ = matrix(c(0.4, -0.2, 0.5, 0.9), ncol = 2)
  ))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticIndepBeta ----

test_that("prob-LogisticIndepBeta works as expected", {
  dlt_model_emptydat <- h_get_logistic_indep_beta(emptydata = TRUE)
  dlt_model <- h_get_logistic_indep_beta(emptydata = FALSE)
  samples <- h_as_samples(
    list(
      phi1 = seq(from = -1.96, to = 1.96, length = 5),
      phi2 = seq(from = -1.96, to = 1.96, length = 5)
    )
  )

  result_emptydat <- prob(20, dlt_model_emptydat, samples)
  result <- prob(20, dlt_model, samples)
  result_expected <- c(
    0.0003968183,
    0.0195350305,
    0.5,
    0.9804649695,
    0.9996031817
  )
  expect_equal(result_emptydat, result_expected, tolerance = 1e-7)
  expect_equal(result, result_expected, tolerance = 1e-7)
})

test_that("prob-LogisticIndepBeta works as expected for scalar samples", {
  dlt_model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(list(phi1 = -1, phi2 = 1))

  result <- prob(c(6, 15), dlt_model, samples)
  expect_equal(result, c(0.6882090, 0.8465832), tolerance = 1e-7)
})

test_that("prob-LogisticIndepBeta works as expected for vectors", {
  dlt_model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(list(phi1 = c(-1, 0.5), phi2 = c(1, 0.6)))

  result <- prob(c(6, 15), dlt_model, samples)
  expect_equal(result, c(0.6882090, 0.8932932), tolerance = 1e-7)
})

test_that("prob-LogisticIndepBeta throws the error when dose is not valid", {
  dlt_model <- h_get_logistic_indep_beta()
  samples <- h_as_samples(list(phi1 = c(-1, 0.5), phi2 = c(1, 0.6)))

  expect_error(
    prob(c(40, 50, 90), dlt_model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, dlt_model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## LogisticIndepBeta-noSamples ----

test_that("prob-LogisticIndepBeta-noSamples works as expected", {
  dlt_model_emptydat <- h_get_logistic_indep_beta(emptydata = TRUE)
  dlt_model <- h_get_logistic_indep_beta(emptydata = FALSE)

  result_emptydat <- prob(300, dlt_model_emptydat)
  result <- prob(300, dlt_model)
  expect_equal(result_emptydat, 0.6, tolerance = 1e-7)
  expect_equal(result, 0.7935871, tolerance = 1e-7)
})

test_that("prob-LogisticIndepBeta-noSamples works as expected for vector dose", {
  dlt_model_emptydat <- h_get_logistic_indep_beta(emptydata = TRUE)
  dlt_model <- h_get_logistic_indep_beta(emptydata = FALSE)

  result_emptydat <- prob(c(500, 1000), dlt_model_emptydat)
  result <- prob(c(500, 1000), dlt_model)
  expect_equal(result_emptydat, c(0.6493251, 0.7113300), tolerance = 1e-7)
  expect_equal(result, c(0.8722965, 0.9371023), tolerance = 1e-7)
})

test_that("prob-LogisticIndepBeta-noSamples throws the error when dose is not valid", {
  dlt_model <- h_get_logistic_indep_beta()
  expect_error(
    prob(-3, dlt_model),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## OneParLogNormalPrior ----

test_that("prob-OneParLogNormalPrior works as expected", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = c(0, 0.5, 1, 2)))

  result <- prob(60, model, samples)
  expect_equal(
    result,
    c(0.9, 0.8405405, 0.7509625, 0.4590874),
    tolerance = 1e-7
  )
})

test_that("prob-OneParLogNormalPrior works as expected for scalar samples", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = 1))

  result <- prob(c(10, 20, 80), model, samples)
  expect_equal(result, c(0.4650659, 0.7509625, 0.7509625), tolerance = 1e-7)
})

test_that("prob-OneParLogNormalPrior works as expected for vectors", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = c(1, 2)))

  result <- prob(c(12, 10), model, samples)
  expect_equal(result, c(0.7509625, 0.1247989), tolerance = 1e-7)
})

test_that("prob-OneParLogNormalPrior throws the error when dose is not valid", {
  model <- h_get_one_par_log_normal_prior()
  samples <- h_as_samples(list(alpha = c(1, 2)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## OneParExpPrior ----

test_that("prob-OneParExpPrior works as expected", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = c(0, 0.5, 1, 2)))

  result <- prob(60, model, samples)
  expect_equal(result, c(1, 0.9486833, 0.9, 0.8100000), tolerance = 1e-7)
})

test_that("prob-OneParExpPrior works as expected for scalar samples", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = 1))

  result <- prob(c(12, 10), model, samples)
  expect_equal(result, c(0.9, 0.7545455), tolerance = 1e-7)
})

test_that("prob-OneParExpPrior works as expected for vectors", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = c(1, 2)))

  result <- prob(c(12, 10), model, samples)
  expect_equal(result, c(0.9, 0.5693388), tolerance = 1e-7)
})

test_that("prob-OneParExpPrior throws the error when dose is not valid", {
  model <- h_get_one_par_exp_prior()
  samples <- h_as_samples(list(theta = c(1, 2)))

  expect_error(
    prob(c(40, 50, 90), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
  expect_error(
    prob(-3, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

# efficacy ----

## Effloglog ----

test_that("efficacy-Effloglog works as expected", {
  model <- h_get_eff_log_log()
  samples <- h_as_samples(
    list(
      theta1 = c(15.1, 32.8, 12.8, 31.5),
      theta2 = c(14.8, 14.8, 4.8, 26),
      nu = c(0, 0, 0, 0)
    )
  )

  result <- efficacy(dose = 75, model = model, samples = samples)
  expect_equal(result, c(36.83751, 54.53751, 19.85, 69.68752), tolerance = 1e-7)
})

test_that("efficacy-Effloglog works as expected for scalar samples", {
  model <- h_get_eff_log_log()
  samples <- h_as_samples(list(theta1 = 15, theta2 = 20, nu = 0))

  result <- efficacy(dose = 75, model = model, samples = samples)
  expect_equal(result, 44.37502, tolerance = 1e-7)
})

test_that("efficacy-Effloglog works as expected for vectors", {
  model <- h_get_eff_log_log()
  samples <- h_as_samples(list(
    theta1 = c(15, 28),
    theta2 = c(20, 32),
    nu = c(0, 1)
  ))

  result <- efficacy(dose = c(75, 90), model = model, samples = samples)
  expect_equal(result, c(44.37502, 76.28504), tolerance = 1e-7)
})

test_that("efficacy-Effloglog throws the error when dose and samples lengths differ", {
  model <- h_get_eff_log_log()
  samples <- h_as_samples(list(
    theta1 = c(15, 28),
    theta2 = c(20, 32),
    nu = c(0, 1)
  ))
  expect_error(
    efficacy(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
})

test_that("efficacy-Effloglog throws the error when dose is negative", {
  model <- h_get_eff_log_log()
  samples <- h_as_samples(list(
    theta1 = c(15, 28),
    theta2 = c(20, 32),
    nu = c(0, 1)
  ))
  expect_error(
    efficacy(-1, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

test_that("efficacy-Effloglog throws the error when sample parameter names are not valid", {
  model <- h_get_eff_log_log()
  samples <- h_as_samples(list(
    theta1_wrong = c(15, 28),
    theta2 = c(20, 32),
    nu = c(0, 1)
  ))
  expect_error(
    efficacy(1, model, samples),
    "Assertion on 'c\\(\"theta1\", \"theta2\"\\)' failed: Must be a subset*"
  )
})

## Effloglog-noSamples ----

test_that("efficacy-Effloglog-noSamples works as expected", {
  model <- h_get_eff_log_log()
  model_emptdat <- h_get_eff_log_log(emptydata = TRUE)

  result <- efficacy(dose = 75, model = model)
  expect_equal(result, 1.141211, tolerance = 1e-6)

  result_emptdat <- efficacy(dose = 75, model = model_emptdat)
  expect_equal(result_emptdat, 1.87099, tolerance = 1e-6)
})

test_that("efficacy-Effloglog-noSamples works as expected for vector dose", {
  model <- h_get_eff_log_log()
  model_emptdat <- h_get_eff_log_log(emptydata = TRUE)

  result <- efficacy(dose = c(75, 90), model = model)
  expect_equal(result, c(1.141211, 1.256280), tolerance = 1e-6)

  result_emptdat <- efficacy(dose = c(75, 90), model = model_emptdat)
  expect_equal(result_emptdat, c(1.87099, 1.965238), tolerance = 1e-6)
})

test_that("efficacy-Effloglog-noSamples throws the error when dose is negative", {
  model <- h_get_eff_log_log()
  expect_error(
    efficacy(-1, model),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

## EffFlexi ----

test_that("efficacy-EffFlexi works as expected", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()

  result <- efficacy(dose = 75, model = model, samples = samples)
  expect_equal(result, c(0.47, 0.48, 0.46, 0.46))
})

test_that("efficacy-EffFlexi works as expected (dose interpolation)", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()

  result_d110 <- efficacy(dose = 110, model = model, samples = samples)
  expect_equal(result_d110, c(1.274, 1.898, -0.072, 2.464))
})

test_that("efficacy-EffFlexi works as expected for row samples", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi(1)

  result <- efficacy(dose = c(75, 200), model = model, samples = samples)
  expect_equal(result, c(0.47, -0.27))
})

test_that("efficacy-EffFlexi works as expected for row samples (match tolerance)", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi(1)

  result <- efficacy(
    dose = c(75.0000000003, 200),
    model = model,
    samples = samples
  )
  expect_equal(result, c(0.47, -0.27))
})

test_that("efficacy-EffFlexi works as expected for row samples (dose interpolation)", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi(1)

  result <- efficacy(dose = c(75, 110), model = model, samples = samples)
  expect_equal(result, c(0.470, 1.274))
})

test_that("efficacy-EffFlexi works as expected for vectors", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()

  result <- efficacy(
    dose = c(25, 75, 200, 300),
    model = model,
    samples = samples
  )
  expect_equal(result, c(0.76, 0.48, -0.40, 2.51))
})

test_that("efficacy-EffFlexi works as expected for vectors (match tolerance)", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()

  result <- efficacy(
    dose = c(25, 75, 200.0000000004, 300),
    model = model,
    samples = samples
  )
  expect_equal(result, c(0.76, 0.48, -0.40, 2.51))
})

test_that("efficacy-EffFlexi works as expected for vectors (dose interpolation)", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()

  result <- efficacy(
    dose = c(50, 140, 275, 210),
    model = model,
    samples = samples
  )
  expect_equal(result, c(0.510, 1.766, 3.750, 7.028))
})

test_that("efficacy-EffFlexi throws warning and returns NA when dose is out of dose grid range", {
  model <- h_get_eff_flexi()
  samples1 <- h_samples_eff_flexi(1)
  samples <- h_samples_eff_flexi()

  expect_warning(
    result_3 <- efficacy(
      dose = c(20, 15, 90),
      model = model,
      samples = samples1
    ),
    "At least one dose out of 20, 15, 90 is outside of the dose grid range"
  )
  expect_identical(result_3, c(NA_real_, NA_real_, 0.746))

  expect_warning(
    result_1a <- efficacy(dose = 20, model = model, samples = samples),
    "At least one dose out of 20 is outside of the dose grid range"
  )
  expect_identical(result_1a, c(NA_real_, NA_real_, NA_real_, NA_real_))

  expect_warning(
    result_1b <- efficacy(dose = 310, model = model, samples = samples),
    "At least one dose out of 310 is outside of the dose grid range"
  )
  expect_identical(result_1b, c(NA_real_, NA_real_, NA_real_, NA_real_))

  expect_warning(
    result_4d <- efficacy(
      dose = c(50, 20, 125, 400),
      model = model,
      samples = samples
    ),
    "At least one dose out of 50, 20, 125, 400 is outside of the dose grid range"
  )
  expect_identical(result_4d, c(0.51, NA_real_, 0.96, NA_real_))
})

test_that("efficacy-EffFlexi throws the error when dose and samples lengths differ", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()
  expect_error(
    efficacy(c(0.4, 0.6, 0.5), model, samples),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 4."
  )
})

test_that("efficacy-EffFlexi throws the error when dose is negative", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()
  expect_error(
    efficacy(-1, model, samples),
    "Assertion on 'dose' failed: Element 1 is not >= 0."
  )
})

test_that("efficacy-EffFlexi throws the error when sample parameter names are not valid", {
  model <- h_get_eff_flexi()
  samples <- h_samples_eff_flexi()
  samples@data <- list(ExpEff_wrong = samples@data$ExpEff)

  expect_error(
    efficacy(25, model, samples),
    "Assertion on '\"ExpEff\"' failed: Must be a subset*"
  )
})

# biomarker ----

## DualEndpoint ----

test_that("biomarker-DualEndpoint works as expected", {
  beta_w <- matrix(c(0.54, 0.61, 0.44, 0.62, 0.66, 0.41, 0.7, 0.56), nrow = 4)
  model <- h_get_dual_endpoint()
  samples <- h_as_samples(list(betaW = beta_w))

  result <- biomarker(xLevel = 2L, model, samples)
  expect_identical(result, beta_w[, 2])
})

test_that("biomarker-DualEndpoint works as expected for xLevel vector", {
  beta_w <- matrix(c(0.54, 0.61, 0.44, 0.62, 0.66, 0.41, 0.7, 0.56), nrow = 4)
  model <- h_get_dual_endpoint()
  samples <- h_as_samples(list(betaW = beta_w))

  result <- biomarker(xLevel = 1:2, model, samples)
  expect_identical(result, beta_w)
})

test_that("biomarker-DualEndpoint throws the error when xLevel is not valid", {
  beta_w <- matrix(c(0.54, 0.61, 0.44, 0.62, 0.66, 0.41, 0.7, 0.56), nrow = 4)
  model <- h_get_dual_endpoint()
  samples <- h_as_samples(list(betaW = beta_w))

  expect_error(
    biomarker(xLevel = 1.5, model, samples),
    "unable to find an inherited method for function 'biomarker' *"
  )
  expect_error(
    biomarker(xLevel = 3L, model, samples),
    "Assertion on 'xLevel' failed: Element 1 is not <= 2."
  )
})

# gain ----

## ModelTox-ModelEff ----

test_that("gain-ModelTox-ModelEff works as expected", {
  model_dle <- h_get_logistic_indep_beta(emptydata = TRUE)
  samples_dle <- h_as_samples(
    list(phi1 = c(1.72, -1.45, -4.52, -1.54), phi2 = c(0.17, 0.79, -0.11, 0.06))
  )
  model_eff <- h_get_eff_log_log(emptydata = TRUE)
  samples_eff <- h_as_samples(
    list(
      theta1 = c(-1.08, -0.87, -1.91, -1.51),
      theta2 = c(1.93, 1.51, 2, 1.73),
      nu = c(6.48, 63.36, 2.14, 20.75)
    )
  )

  result <- gain(dose = 75, model_dle, samples_dle, model_eff, samples_eff)
  expect_equal(
    result,
    c(0.1388810, 0.1662916, 1.0205899, 0.8068247),
    tolerance = 1e-7
  )
})

test_that("gain-ModelTox-ModelEff works as expected for scalar samples", {
  model_dle <- h_get_logistic_indep_beta(emptydata = TRUE)
  samples_dle <- h_as_samples(list(phi1 = 1.72, phi2 = 0.17))
  model_eff <- h_get_eff_log_log(emptydata = TRUE)
  samples_eff <- h_as_samples(list(theta1 = -1.08, theta2 = 1.93, nu = 6.48))

  result <- gain(
    dose = c(50, 175),
    model_dle,
    samples_dle,
    model_eff,
    samples_eff
  )
  expect_equal(result, c(0.1325413, 0.1449772), tolerance = 1e-7)
})

test_that("gain-ModelTox-ModelEff works as expected for vectors", {
  model_dle <- h_get_logistic_indep_beta(emptydata = TRUE)
  samples_dle <- h_as_samples(list(phi1 = c(1.72, -1.45), phi2 = c(0.17, 0.79)))
  model_eff <- h_get_eff_log_log(emptydata = TRUE)
  samples_eff <- h_as_samples(
    list(theta1 = c(-1.08, -0.87), theta2 = c(1.93, 1.51), nu = c(6.48, 63.36))
  )

  result <- gain(
    dose = c(50, 175),
    model_dle,
    samples_dle,
    model_eff,
    samples_eff
  )
  expect_equal(result, c(0.1325413, 0.1083962), tolerance = 1e-6)
})

test_that("gain-ModelTox-ModelEff throws the error when dose is not of valid length", {
  model_dle <- h_get_logistic_indep_beta(emptydata = TRUE)
  samples_dle <- h_as_samples(list(phi1 = c(1.72, -1.45), phi2 = c(0.17, 0.79)))
  model_eff <- h_get_eff_log_log(emptydata = TRUE)
  samples_eff <- h_as_samples(
    list(theta1 = c(-1.08, -0.87), theta2 = c(1.93, 1.51), nu = c(6.48, 63.36))
  )

  expect_error(
    gain(dose = c(50, 75, 125), model_dle, samples_dle, model_eff, samples_eff),
    "Assertion on 'dose' failed: x is of length 3 which is not allowed; the allowed lengths are: 1 or 2."
  )
})

## ModelTox-Effloglog-noSamples ----

test_that("gain-ModelTox-Effloglog-noSamples works as expected", {
  model_dle <- h_get_logistic_indep_beta(emptydata = FALSE)
  model_eff <- h_get_eff_log_log(emptydata = TRUE)

  result <- gain(dose = 75, model_dle = model_dle, model_eff = model_eff)
  expect_equal(result, 1.034771, tolerance = 10e-7)
})

test_that("gain-ModelTox-Effloglog-noSamples works as expected for vector dose", {
  model_dle <- h_get_logistic_indep_beta(emptydata = FALSE)
  model_eff <- h_get_eff_log_log(emptydata = TRUE)

  result <- gain(dose = c(50, 75), model_dle = model_dle, model_eff = model_eff)
  expect_equal(result, c(1.090325, 1.034771), tolerance = 10e-7)
})

# update ----

## ModelPseudo ----

test_that("update-ModelPseudo works as expected for LogisticIndepBeta", {
  model <- h_get_logistic_indep_beta(emptydata = TRUE)
  new_data <- h_get_data()

  result <- update(object = model, data = new_data)
  model@phi1 <- -5.090751
  model@phi2 <- 0.933697
  model@Pcov[] <- matrix(c(9.455109, -2.023160, -2.023160, 0.452532), nrow = 2)
  model@data <- new_data
  expect_equal(result, model, tolerance = 10e-8)
})

test_that("update-ModelPseudo works as expected for Effloglog", {
  model <- h_get_eff_log_log(emptydata = TRUE)
  new_data <- h_get_data_dual()

  result <- update(object = model, data = new_data)
  expect_snap(result)
})

test_that("update-ModelPseudo works as expected for EffFlexi", {
  model <- h_get_eff_flexi(emptydata = TRUE)
  new_data <- h_get_data_dual()

  result <- update(object = model, data = new_data)
  expect_snap(result)
})

test_that("update-ModelPseudo throws the error when data is not an object of Data class", {
  model <- h_get_logistic_indep_beta(emptydata = TRUE)
  new_data <- h_get_data()
  new_data <- h_slots(new_data, names = slotNames(new_data)) # A list.

  expect_error(
    update(object = model, data = new_data),
    "Assertion on 'data' failed: Must inherit from class 'Data' *"
  )
})
