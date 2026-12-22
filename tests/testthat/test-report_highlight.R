test_that("target annotations follow true grid doses and target conventions", {
  sims <- oc_test_sims()
  safe <- toxic <- sims
  safe@truth <- function(dose) rep(.05, length(dose))
  toxic@truth <- function(dose) rep(.5, length(dose))
  x <- SimulationsSummaryList(
    A = sims,
    Safe = safe,
    Toxic = toxic,
    target = c(.1, .2)
  )
  stats <- c(
    selection = "dose_selection",
    patients = "n_pat_per_dose",
    "n_dlt_mean"
  )
  plain <- report_oc_overview(x, stats = stats)
  out <- report_oc_overview(
    x,
    stats = stats,
    highlight = list(selection = "target_dose", patients = "target_dose")
  )
  a <- attr(out, "cell_annotations")
  expect_equal(a$scenario, c("A", "A", "Toxic", "A", "A"))
  expect_equal(
    a$stat,
    c(
      "selection::1",
      "selection::2",
      "selection::none",
      "patients::1",
      "patients::2"
    )
  )
  expect_equal(a$role[3], "correct_no_recommendation")
  expect_equal(out$value, plain$value)
  expect_equal(out$formatted, plain$formatted)
  metadata <- attr(out, "cell_metadata")
  expect_equal(
    metadata$dose[metadata$scenario == "A" & metadata$stat == "selection::2"],
    2
  )
  expect_true(metadata$none[
    metadata$scenario == "A" & metadata$stat == "selection::none"
  ])
  scalar <- report_oc_overview(
    SimulationsSummaryList(A = sims, Safe = safe, Toxic = toxic, target = .25),
    stats = "dose_selection",
    highlight = list(dose_selection = "target_dose")
  )
  expect_equal(
    attr(scalar, "cell_annotations")$stat,
    c("dose_selection::2", "dose_selection::4", "dose_selection::none")
  )
})

test_that("extremes compare first components within each scenario and statistic", {
  sims <- oc_test_sims()
  custom <- OCStat(
    "Metric",
    function(sims, summary, scenario) {
      if (scenario == "A") {
        list(first = c(2, 100), second = c(3, 0), third = c(3, -1))
      } else {
        list(first = c(8, 0), second = c(4, 100), third = c(NA_real_, 1))
      }
    },
    "%.1f (%.1f)"
  )
  x <- SimulationsSummaryList(A = sims, B = sims)
  out <- report_oc_overview(
    x,
    stats = list(metric = custom),
    highlight = list(metric = "highest")
  )
  a <- attr(out, "cell_annotations")
  expect_equal(a$scenario, c("A", "A", "B"))
  expect_equal(a$stat, c("metric::second", "metric::third", "metric::first"))
  low <- report_oc_overview(
    x,
    stats = list(metric = custom),
    highlight = list(metric = "lowest")
  )
  expect_equal(
    attr(low, "cell_annotations")$stat,
    c("metric::first", "metric::second")
  )
  detail <- report_oc_detail(
    x,
    sd = TRUE,
    highlight = list(n_pat_per_dose = "highest", true_prob = "lowest")
  )
  a <- attr(detail, "cell_annotations")
  expect_equal(a$column, c("2", "2", "1", "1"))
  expect_false(any(a$column %in% c("SUM", "STOP", "MAX")))
  tied <- report_oc_overview(
    x,
    stats = "dose_selection",
    highlight = list(dose_selection = "highest")
  )
  expect_equal(
    attr(tied, "cell_annotations")$stat,
    rep(c("dose_selection::none", "dose_selection::1", "dose_selection::2"), 2)
  )
})

test_that("highlighting validates rules, eligibility and cell identity", {
  x <- SimulationsSummaryList(A = oc_test_sims())
  expect_error(
    report_oc_overview(x, highlight = list(unknown = "highest")),
    "selected statistic"
  )
  expect_error(
    report_oc_overview(x, highlight = list(n_pat_mean = "other")),
    "rules"
  )
  expect_error(
    report_oc_overview(x, highlight = list(n_pat_mean = "highest")),
    "multiple rows"
  )
  expect_error(
    report_oc_overview(x, highlight = list(n_pat_mean = "target_dose")),
    "dose metadata"
  )
  custom <- OCStat("Custom", function(sims, summary, scenario) {
    list(`1` = 1, `2` = 2)
  })
  expect_error(
    report_oc_overview(
      x,
      stats = list(custom = custom),
      highlight = list(custom = "target_dose")
    ),
    "dose metadata"
  )
  out <- report_oc_overview(
    x,
    stats = "true_prob",
    highlight = list(true_prob = "target_dose")
  )
  attr(out, "cell_annotations") <- dplyr::bind_rows(
    attr(out, "cell_annotations"),
    attr(out, "cell_annotations")
  )
  expect_error(report_table(out, "data.frame"), "unique")
})

test_that("layout, labels, filtering, pagination and transpose preserve highlighted cells", {
  sims <- oc_test_sims()
  x <- SimulationsSummaryList(A = sims, B = sims, target = c(.1, .2))
  out <- report_oc_overview(
    x,
    stats = c("dose_selection", "n_pat_mean"),
    labels = list(dose_selection = c(`1` = "One", `2` = "Two")),
    row_groups = c(dose_selection = "Selection", n_pat_mean = "Patients"),
    highlight = list(dose_selection = "target_dose")
  )
  display <- report_table(out, "data.frame")
  a <- attr(display, "cell_annotations")
  expect_equal(a$row, c(2L, 3L, 2L, 3L))
  expect_equal(a$column, c(3L, 3L, 4L, 4L))
  expect_equal(
    attr(
      report_table(out[rev(seq_len(nrow(out))), ], "data.frame"),
      "cell_annotations"
    ),
    a
  )
  alternate <- report_table(out, "data.frame", layout = "scenarios")
  expect_equal(attr(alternate, "cell_annotations")$row, c(1L, 1L, 2L, 2L))
  expect_equal(attr(alternate, "cell_annotations")$column, c(3L, 4L, 3L, 4L))
  pages <- report_paginate(out, max_cols = 3)
  expect_length(pages, 2)
  expect_equal(attr(pages[[2]], "cell_annotations")$scenario, c("B", "B"))
  expect_equal(
    attr(report_table(pages[[2]], "data.frame"), "cell_annotations")$column,
    c(3L, 3L)
  )
  transposed <- report_transpose(out)
  ta <- attr(report_table(transposed, "data.frame"), "cell_annotations")
  expect_equal(ta$row, c(1L, 1L, 2L, 2L))
  expect_equal(ta$column, c(3L, 4L, 3L, 4L))
  expect_identical(report_transpose(transposed), out)
  filtered <- out[out$stat != "dose_selection::1", ]
  expect_equal(
    nrow(attr(report_table(filtered, "data.frame"), "cell_annotations")),
    2
  )
  expect_false(any(grepl("<|style=", as.character(report_table(out, "kable")))))
})

test_that("detail target cells survive absent grid doses and display transformations", {
  sims <- oc_test_sims()
  smaller <- sims
  smaller@data <- lapply(smaller@data, function(data) {
    data@doseGrid <- c(1, 2)
    data
  })
  x <- SimulationsSummaryList(A = sims, B = smaller, target = c(.2, .4))
  out <- report_oc_detail(x, highlight = list(true_prob = "target_dose"))
  a <- attr(out, "cell_annotations")
  expect_equal(a$column, c("2", "4", "2"))
  expect_equal(a$scenario, c("A", "A", "B"))
  expect_equal(
    attr(report_table(out, "data.frame"), "cell_annotations")$row,
    c(4L, 4L, 8L)
  )
  pages <- report_paginate(out, max_cols = 4)
  expect_equal(
    nrow(attr(report_table(pages[[1]], "data.frame"), "cell_annotations")),
    2L
  )
  expect_equal(
    nrow(attr(
      report_table(report_transpose(out), "data.frame"),
      "cell_annotations"
    )),
    3L
  )
})

test_that("gt applies styles at the mapped cells", {
  skip_if_not_installed("gt")
  x <- SimulationsSummaryList(A = oc_test_sims(), target = c(.1, .2))
  for (out in list(
    report_oc_overview(
      x,
      stats = "true_prob",
      highlight = list(true_prob = "target_dose")
    ),
    report_oc_detail(
      x,
      stats = "true_prob",
      highlight = list(true_prob = "target_dose")
    )
  )) {
    for (table in list(out, report_transpose(out))) {
      gt <- report_table(
        table,
        "gt",
        highlight_style = list(fill = "#ABCDEF", bold = FALSE)
      )
      expect_equal(nrow(gt$`_styles`), 2L)
      expect_match(gt::as_raw_html(gt), "#ABCDEF", fixed = TRUE)
    }
  }
  expect_error(
    report_table(out, "gt", highlight_style = list(fill = "invalid")),
    "hexadecimal"
  )
  preset <- report_oc_overview_comprehensive(
    x,
    highlight = list(dose_selection = "target_dose")
  )
  expect_equal(nrow(attr(preset, "cell_annotations")), 2L)
})


test_that("unavailable first components never produce highlights", {
  x <- SimulationsSummaryList(A = oc_test_sims())
  missing_stat <- OCStat(
    "Missing",
    function(sims, summary, scenario) {
      list(a = c(NA_real_, 10), b = c(NA_real_, 20))
    },
    "%.1f (%.1f)"
  )
  for (rule in c("highest", "lowest")) {
    out <- report_oc_overview(
      x,
      stats = list(metric = missing_stat),
      highlight = stats::setNames(list(rule), "metric")
    )
    expect_equal(nrow(attr(out, "cell_annotations")), 0L)
    expect_null(attr(
      report_oc_overview(x, highlight = list()),
      "cell_annotations"
    ))
  }
  expect_equal(h_highlight_style(list())$bold, TRUE)
})

test_that("custom dose-row statistics opt into target highlighting with a flag", {
  sims <- oc_test_sims()
  toxic <- sims
  toxic@truth <- function(dose) rep(.6, length(dose))
  x <- SimulationsSummaryList(A = sims, Toxic = toxic, target = c(.1, .2))
  custom <- OCStat(
    "Custom count",
    function(sims, summary, scenario) {
      # Deliberately reorder and omit dose 4 to exercise matching by identity.
      list(`2` = c(20, 2), none = c(5, 1), `1` = c(10, 3))
    },
    format = "%.0f (%.0f)",
    dose_rows = TRUE
  )
  expect_true(custom$dose_rows)
  overview <- report_oc_overview(
    x,
    stats = list(custom = custom),
    highlight = list(custom = "target_dose")
  )
  annotations <- attr(overview, "cell_annotations")
  expect_equal(annotations$scenario, c("A", "A", "Toxic"))
  expect_equal(annotations$stat, c("custom::2", "custom::1", "custom::none"))
  expect_equal(
    annotations$role,
    c("target_dose", "target_dose", "correct_no_recommendation")
  )
  expect_equal(overview$value[[1]], c(20, 2))
  custom$fun <- function(sims, summary, scenario) {
    list(`2` = c(20, 2), `1` = c(10, 3))
  }
  detail <- report_oc_detail(
    x,
    stats = list(custom = custom),
    highlight = list(custom = "target_dose")
  )
  expect_equal(attr(detail, "cell_annotations")$column, c("1", "2"))
  expect_equal(attr(detail, "cell_annotations")$scenario, c("A", "A"))
  expect_true(all(is.na(detail$value[[3L]])))

  custom$fun <- function(sims, summary, scenario) c(NA_real_, NA_real_)
  unavailable <- report_oc_overview(
    x,
    stats = list(custom = custom),
    highlight = list(custom = "target_dose")
  )
  expect_equal(nrow(attr(unavailable, "cell_annotations")), 0L)
  custom$fun <- function(sims, summary, scenario) list(`3` = 1)
  expect_error(
    report_oc_overview(x, stats = list(custom = custom)),
    "grid doses"
  )
  custom$fun <- function(sims, summary, scenario) 1
  expect_error(
    report_oc_overview(x, stats = list(custom = custom)),
    "named list"
  )
  expect_error(OCStat("Invalid", custom$fun, dose_rows = NA), "May not be NA")
  expect_error(OCStat("Invalid", custom$fun, dose_rows = "yes"), "logical")
  expect_false(OCStat("Default", custom$fun)$dose_rows)
})
