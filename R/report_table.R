#' Render a Reporting Table
#'
#' Render reporting objects or their classed tidy tibbles. Toxicity scenario
#' tables have scenarios as rows and doses as columns. Numeric probabilities
#' are rounded only for display. Use [tidy()] to obtain unrounded long data.
#'
#' @param x A reporting object, classed reporting tibble, or nonempty list
#'   of these.
#' @param format Renderer: `"kable"` (pipe markdown, the default) or `"gt"`
#'   (requires the suggested package `gt`), or `"data.frame"` for a flat
#'   display table with rounded strings and identifier metadata.
#' @param column_widths Result-column sizing: `"auto"` (the default) keeps
#'   the renderer's automatic widths; `"equal"` gives result columns equal
#'   widths of 130 pixels in `"gt"` output, leaving identifier columns
#'   flexible. Ignored for `"kable"` and `"data.frame"` output.
#' @param highlight_style For overview, detail and transposed reports, a named
#'   list with `fill`, `color` (six-digit hexadecimal colours), and `bold`.
#'   Defaults to pale green fill and bold black text. Used by HTML/gt rendering;
#'   pipe markdown omits cell styling and data frames retain annotations in the
#'   `cell_annotations` attribute. These display coordinates include identifier
#'   columns. Source reports store semantic keys instead, in `cell_annotations`,
#'   the requested rules in `highlight`, and dose identity in
#'   `cell_metadata`. Preserve these attributes and cell identities when editing
#'   reports; arbitrary transformations that strip metadata lose highlighting.
#' @param ... Arguments passed to the renderer, such as `caption` for kable.
#' @param digits Non-negative number of decimal places used for display.
#' @param scenario_column_label Heading for the scenario column in toxicity
#'   scenario tables. Defaults to `"Scenario"`.
#' @param dose_labels Character headings for toxicity scenario doses, in their
#'   displayed order. Defaults to `paste("Dose", unique(x$dose))`. For paginated
#'   tables, name the vector by dose so each page selects its own headings.
#' @param title,spanner Optional title and result-column heading, defaulting to
#'   stored metadata where available. Use `NULL` to remove a stored heading.
#' @param scenario_labels,column_labels,probability_labels Optional named display-label overrides.
#' @param row_groups,layout Grouping and layout overrides as in [report_oc_overview()],
#'   defaulting to stored values. Changing layout only affects rendering.
#' @return A `knitr_kable`, `gt_tbl`, or formatted data frame. For a list of reporting
#'   tables, a `report_tables` list of rendered tables, displayed consecutively
#'   by knitr. See [report_paginate()] to split wide tables.
#' @details Bare reporting objects in R Markdown or Quarto use pipe markdown,
#'   including for Word output. Standalone Word tables can also be saved using
#'   `report_table(x, format = "gt") |> gt::gtsave("table.docx")`. This
#'   requires `gt`, `rmarkdown`, and Pandoc. Cell styles from `tab_style()` are
#'   HTML-specific; use [report_export()] for editable Word or Excel exports
#'   preserving semantic highlights. Save each rendered part separately
#'   when exporting a paginated table.
#' @examples
#' truths <- ToxicityScenarios(dose_grid = c(5, 10), scenarios = list(Low = function(dose) dose / 20))
#' report_table(truths, scenario_column_label = "Setting",
#'   dose_labels = c("5 mg", "10 mg"))
#' @seealso [report_paginate()], [gt::gtsave()]
#' @export
report_table <- function(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal")
) {
  UseMethod("report_table")
}

#' @rdname report_table
#' @export
report_table.ToxicityScenarios <- function(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  scenario_column_label = "Scenario",
  dose_labels = paste("Dose", x@dose_grid)
) {
  report_table(
    tidy(x),
    format = format,
    ...,
    scenario_column_label = scenario_column_label,
    dose_labels = dose_labels
  )
}

#' @rdname report_table
#' @export
report_table.tbl_ToxicityScenarios <- function(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  digits = 3L,
  scenario_column_label = "Scenario",
  dose_labels = paste("Dose", unique(x$dose))
) {
  format <- match.arg(format)
  column_widths <- match.arg(column_widths)
  assert_count(digits)
  scenarios <- unique(x$scenario)
  doses <- unique(x$dose)
  assert_string(scenario_column_label, min.chars = 1L)
  headers <- if (!is.null(names(dose_labels))) {
    if (
      anyNA(names(dose_labels)) ||
        any(!nzchar(names(dose_labels))) ||
        anyDuplicated(names(dose_labels))
    ) {
      stop("Named dose labels must have unique, nonempty dose names.")
    }
    unname(dose_labels[match(as.character(doses), names(dose_labels))])
  } else {
    dose_labels
  }
  if (
    !is.character(headers) ||
      length(headers) != length(doses) ||
      anyNA(headers) ||
      any(!nzchar(trimws(headers))) ||
      anyDuplicated(c(scenario_column_label, headers))
  ) {
    stop(
      "Dose labels must be nonempty, unique character headings, distinct from the scenario column label."
    )
  }
  # Index explicitly so reordering the long tibble does not change cell pairing.
  keys <- paste(match(x$scenario, scenarios), match(x$dose, doses), sep = ":")
  if (
    anyDuplicated(keys) || length(keys) != length(scenarios) * length(doses)
  ) {
    stop(
      "The toxicity scenario table requires exactly one row per scenario and dose."
    )
  }
  wide <- data.frame(scenarios, check.names = FALSE)
  names(wide) <- scenario_column_label
  for (i in seq_along(doses)) {
    wide[[headers[i]]] <- x$prob[
      match(paste(seq_along(scenarios), i, sep = ":"), keys)
    ]
  }
  if (format == "data.frame") {
    return(h_report_display(
      wide,
      names(wide),
      1L,
      digits = digits,
      column_label = "Dose"
    ))
  }
  if (format == "kable") {
    return(knitr::kable(
      wide,
      format = "pipe",
      digits = digits,
      format.args = list(nsmall = digits),
      row.names = FALSE,
      ...
    ))
  }
  if (!requireNamespace("gt", quietly = TRUE)) {
    stop(
      "Package 'gt' is required for format = 'gt'. Please install it.",
      call. = FALSE
    )
  }
  table <- gt::gt(wide, ...)
  table <- h_report_column_widths(table, headers, column_widths)
  gt::fmt_number(table, columns = seq_along(doses) + 1L, decimals = digits)
}

#' @rdname knit_print
#' @export
knit_print.ToxicityScenarios <- function(x, ..., options = NULL) {
  h_knit_report_table(x, ...)
}

#' @rdname knit_print
#' @export
knit_print.tbl_ToxicityScenarios <- function(x, ..., options = NULL) {
  knit_print.ToxicityScenarios(x, ..., options = options)
}

#' @rdname report_table
#' @export
report_table.list <- function(x, format = c("kable", "gt", "data.frame"), ...) {
  format <- match.arg(format)
  if (!length(x)) {
    stop("x must be a nonempty list of reporting tables.")
  }
  result <- lapply(x, report_table, format = format, ...)
  structure(result, class = c("report_tables", "list"))
}

#' @rdname knit_print
#' @export
knit_print.report_tables <- function(x, ..., options = NULL) {
  parts <- lapply(x, knitr::knit_print, ..., options = options)
  meta <- unlist(lapply(parts, attr, "knit_meta"), recursive = FALSE)
  knitr::asis_output(
    paste(
      vapply(
        parts,
        function(part) trimws(paste(part, collapse = "\n")),
        character(1)
      ),
      collapse = "\n\n"
    ),
    meta = meta
  )
}

#' Render a Single Reporting Table as Pipe Markdown for Knitr
#' @param x A reporting object or classed reporting tibble.
#' @param asis Whether to wrap the result for knitr.
#' @param ... Arguments passed to [report_table()].
#' @return Markdown, optionally wrapped in `knitr::asis_output()`.
#' @keywords internal
#' @noRd
h_knit_report_table <- function(x, ..., asis = TRUE) {
  assert_flag(asis)
  result <- paste0(
    paste(
      report_table(x, format = "kable", ...),
      collapse = "\n"
    ),
    "\n\n"
  )
  if (asis) knitr::asis_output(result) else result
}


#' Set Equal Widths for Report Result Columns
#' @param table A rendered `gt_tbl`.
#' @param columns Names of result columns, excluding identifiers.
#' @param column_widths Validated sizing mode, `"auto"` or `"equal"`.
#' @return The table with result-column widths applied.
#' @keywords internal
#' @noRd
h_report_column_widths <- function(table, columns, column_widths) {
  if (column_widths == "equal" && length(columns)) {
    table <- gt::cols_width(
      table,
      .list = list(rlang::new_formula(columns, "130px"))
    )
    # Quarto's table processing can discard gt's colgroup widths.
    table <- gt::tab_options(table, quarto.disable_processing = TRUE)
  }
  table
}
