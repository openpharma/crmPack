#' Export an Editable Reporting Table
#'
#' Write Word or Excel tables from the shared flat display representation,
#' preserving resolved cell highlighting without exporting HTML or CSS.
#'
#' @param x A reporting object accepted by [report_table()], or a nonempty list
#'   such as the result of [report_paginate()]. Transposed reports are supported.
#' @param file Destination with extension `.docx` or `.xlsx`.
#' @param highlight_style Named list of `fill`, `color` (six-digit hexadecimal
#'   colours), and `bold`; omitted entries use pale green, black and TRUE.
#' @param ... Display arguments passed to [report_table()], such as `layout`,
#'   `scenario_labels`, or `digits`.
#' @return The destination path, invisibly.
#' @details Word requires the suggested package `flextable`; Excel requires
#'   `openxlsx2`. Identifiers and row groups appear as ordinary columns; native
#'   gt spanners and footnotes are not transferred. Each list element becomes
#'   a separate Word table or Excel sheet. Titles are retained. Excel cells
#'   contain formatted display strings, including composite summaries; this is
#'   an editable presentation export, not an export of raw numeric analysis data.
#'   Use the source reporting tibble's `value` column for unrounded data.
#'   Existing destination files are overwritten.
#' @examples
#' \dontrun{
#' report_export(overview, "overview.docx")
#' report_export(report_paginate(overview), "overview.xlsx")
#' }
#' @export
report_export <- function(
  x,
  file,
  highlight_style = list(fill = "#E2F0D9", color = "#000000", bold = TRUE),
  ...
) {
  assert_string(file, min.chars = 1L)
  extension <- tolower(tools::file_ext(file))
  if (!extension %in% c("docx", "xlsx")) {
    stop("file must have extension .docx or .xlsx.")
  }
  style <- h_highlight_style(highlight_style)
  package <- if (extension == "docx") "flextable" else "openxlsx2"
  if (!requireNamespace(package, quietly = TRUE)) {
    stop(sprintf(
      "Package '%s' is required for .%s export.",
      package,
      extension
    ))
  }
  pages <- if (inherits(x, "report_tables") || (is.list(x) && !is.object(x))) {
    x
  } else {
    list(x)
  }
  if (!length(pages)) {
    stop("x must contain at least one reporting table.")
  }
  displays <- lapply(pages, report_table, format = "data.frame", ...)
  if (extension == "docx") {
    tables <- lapply(displays, function(display) {
      table <- flextable::flextable(display)
      table <- flextable::set_header_labels(
        table,
        values = stats::setNames(
          as.list(attr(display, "display_labels")),
          names(display)
        )
      )
      a <- attr(display, "cell_annotations")
      if (!is.null(a)) {
        for (i in seq_len(nrow(a))) {
          table <- flextable::bg(
            table,
            i = a$row[i],
            j = a$column[i],
            bg = style$fill
          )
          table <- flextable::color(
            table,
            i = a$row[i],
            j = a$column[i],
            color = style$color
          )
          table <- flextable::bold(
            table,
            i = a$row[i],
            j = a$column[i],
            bold = style$bold
          )
        }
      }
      title <- attr(display, "title")
      if (!is.null(title)) {
        table <- flextable::set_caption(table, caption = title)
      }
      flextable::autofit(table)
    })
    flextable::save_as_docx(values = tables, path = file)
  } else {
    workbook <- openxlsx2::wb_workbook()
    for (i in seq_along(displays)) {
      display <- displays[[i]]
      sheet <- paste("Table", i)
      workbook <- openxlsx2::wb_add_worksheet(workbook, sheet = sheet)
      title <- attr(display, "title")
      start <- if (is.null(title)) 1L else 2L
      if (!is.null(title)) {
        workbook <- openxlsx2::wb_add_data(
          workbook,
          sheet = sheet,
          x = title,
          start_row = 1L,
          col_names = FALSE
        )
      }
      # Display headings may repeat; write them separately to preserve labels.
      workbook <- openxlsx2::wb_add_data(
        workbook,
        sheet = sheet,
        x = matrix(attr(display, "display_labels"), nrow = 1L),
        start_row = start,
        col_names = FALSE
      )
      workbook <- openxlsx2::wb_add_data(
        workbook,
        sheet = sheet,
        x = display,
        start_row = start + 1L,
        col_names = FALSE
      )
      a <- attr(display, "cell_annotations")
      if (!is.null(a)) {
        for (j in seq_len(nrow(a))) {
          dims <- openxlsx2::wb_dims(
            rows = a$row[j] + start,
            cols = a$column[j]
          )
          workbook <- openxlsx2::wb_add_fill(
            workbook,
            sheet = sheet,
            dims = dims,
            color = openxlsx2::wb_color(style$fill)
          )
          workbook <- openxlsx2::wb_add_font(
            workbook,
            sheet = sheet,
            dims = dims,
            color = openxlsx2::wb_color(style$color),
            bold = style$bold,
            update = TRUE
          )
        }
      }
    }
    openxlsx2::wb_save(workbook, file = file, overwrite = TRUE)
  }
  invisible(file)
}
