test_that("named configurations preserve scenario identity and support rendering", {
  x <- SimulationsSummaryList(
    Low = oc_test_sims(),
    High = oc_test_sims(),
    target = c(.1, .2)
  )
  wrappers <- list(
    report_oc_overview_comprehensive,
    report_oc_overview_recommendation,
    report_oc_overview_trial_outcomes,
    report_oc_detail_mean_sd
  )
  for (wrapper in wrappers) {
    out <- wrapper(
      x,
      title = "Study results",
      scenario_labels = c(Low = "Low risk")
    )
    expect_equal(unique(out$scenario), c("Low", "High"))
    rendered <- wrapper(
      x,
      title = "Study results",
      scenario_labels = c(Low = "Low risk"),
      format = "kable"
    )
    expect_s3_class(rendered, "knitr_kable")
    expect_match(paste(rendered, collapse = "\n"), "Study results")
    expect_match(paste(rendered, collapse = "\n"), "Low risk")
  }
  bayer <- report_oc_overview_comprehensive(x)
  expect_true(all(
    c("n_pat_quantiles", "n_above_target_quantiles", "n_cohorts_quantiles") %in%
      bayer$stat
  ))
  expect_equal(
    bayer$value[[which(bayer$stat == "n_pat_quantiles")[1]]],
    as.numeric(quantile(c(3, 2, 0), c(.1, .9)))
  )
  expect_true(any(grepl("Patients per dose, mean", attr(bayer, "row_groups"))))
  bi <- report_oc_overview_recommendation(x)
  expect_true("prop_mtd_none" %in% bi$stat)
  pmda <- report_oc_overview_trial_outcomes(x)
  expect_true("max_without_mtd" %in% pmda$stat)
  merck <- report_oc_detail_mean_sd(x)
  expect_equal(merck$value[[1]], c(1 / 3, sd(c(1, 0, 0))))
})
