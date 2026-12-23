#' Read One XML Part from an Office Artifact
#' @param file Office ZIP archive.
#' @param part Relative XML part name.
#' @return XML text.
#' @keywords internal
read_report_xml <- function(file, part) {
  connection <- unz(file, part)
  on.exit(close(connection))
  paste(readLines(connection, warn = FALSE), collapse = "")
}

test_that("Word exports contain native shading and bold at the selected cells", {
  skip_if_not_installed("flextable")
  x <- SimulationsSummaryList(A = oc_test_sims(), target = c(.1, .2))
  out <- report_oc_overview(
    x,
    stats = "true_prob",
    title = "True toxicity",
    highlight = list(true_prob = "target_dose")
  )
  file <- tempfile(fileext = ".docx")
  on.exit(unlink(file))
  expect_identical(report_export(out, file), file)
  xml <- read_report_xml(file, "word/document.xml")
  cells <- regmatches(xml, gregexpr("<w:tc>.*?</w:tc>", xml))[[1L]]
  shaded <- grepl('w:fill="E2F0D9"', cells, fixed = TRUE)
  expect_equal(which(shaded), c(4L, 6L))
  expect_true(all(grepl('<w:b w:val="true"', cells[shaded], fixed = TRUE)))
  expect_match(cells[4L], "0.100", fixed = TRUE)
  expect_match(cells[6L], "0.200", fixed = TRUE)
  expect_match(xml, "True toxicity", fixed = TRUE)
  report_export(
    report_transpose(out),
    file,
    highlight_style = list(fill = "#ABCDEF")
  )
  xml <- read_report_xml(file, "word/document.xml")
  expect_match(xml, 'w:fill="ABCDEF"', fixed = TRUE)
})

test_that("Excel exports contain native fill and font styles at the selected addresses", {
  skip_if_not_installed("openxlsx2")
  x <- SimulationsSummaryList(A = oc_test_sims(), target = c(.1, .2))
  out <- report_oc_overview(
    x,
    stats = "true_prob",
    title = "True toxicity",
    highlight = list(true_prob = "target_dose")
  )
  file <- tempfile(fileext = ".xlsx")
  on.exit(unlink(file))
  report_export(out, file)
  sheet <- read_report_xml(file, "xl/worksheets/sheet1.xml")
  styles <- read_report_xml(file, "xl/styles.xml")
  expect_match(styles, 'rgb="FFE2F0D9"', fixed = TRUE)
  expect_match(styles, '<b val="1"/>', fixed = TRUE)
  cells <- regmatches(sheet, gregexpr("<c .*?</c>", sheet))[[1L]]
  style_at <- function(address) {
    cell <- cells[grepl(paste0('r="', address, '"'), cells, fixed = TRUE)]
    sub('.* s="([0-9]+)".*', "\\1", cell)
  }
  expect_equal(style_at("B3"), style_at("B4"))
  expect_false(identical(style_at("B3"), style_at("B5")))
  cell_xfs <- sub(".*<cellXfs[^>]*>(.*?)</cellXfs>.*", "\\1", styles)
  xfs <- regmatches(cell_xfs, gregexpr("<xf[^>]*/>", cell_xfs))[[1L]]
  selected_style <- xfs[as.integer(style_at("B3")) + 1L]
  expect_match(selected_style, 'fillId="2"', fixed = TRUE)
  expect_match(selected_style, 'fontId="1"', fixed = TRUE)
  workbook <- openxlsx2::wb_load(file)
  data <- openxlsx2::wb_to_df(workbook, sheet = 1, start_row = 2)
  expect_equal(as.character(data[[2L]]), c("0.100", "0.200", "0.400"))
  report_export(list(out, report_transpose(out)), file)
  expect_match(
    read_report_xml(file, "xl/workbook.xml"),
    'name="Table 2"',
    fixed = TRUE
  )
  expect_match(
    read_report_xml(file, "xl/worksheets/sheet2.xml"),
    'r="C3"',
    fixed = TRUE
  )
})

test_that("export validates destination and portable styles", {
  expect_error(report_export(NULL, "table.pdf"), "extension")
  expect_error(
    report_export(NULL, "table.docx", highlight_style = list(bold = NA)),
    "May not be NA"
  )
  expect_error(
    report_export(NULL, "table.xlsx", highlight_style = list(css = "invalid")),
    "named list"
  )
})
