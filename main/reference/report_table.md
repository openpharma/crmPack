# Render a Reporting Table

Render reporting objects or their classed tidy tibbles. Toxicity
scenario tables have scenarios as rows and doses as columns. Numeric
probabilities are rounded only for display. Use
[`tidy()`](https://docs.crmpack.org/reference/tidy.md) to obtain
unrounded long data.

## Usage

``` r
# S3 method for class 'tbl_DataScenarios'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  digits = 3L,
  probability_labels = NULL,
  column_labels = NULL
)

# S3 method for class 'tbl_DataScenario'
report_table(x, format = c("kable", "gt", "data.frame"), ...)

# S3 method for class 'DataScenario'
report_table(x, format = c("kable", "gt", "data.frame"), ...)

# S3 method for class 'tbl_OCDetail'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  title = attr(x, "title"),
  scenario_labels = NULL,
  column_labels = NULL,
  highlight_style = list(fill = "#E2F0D9", color = "#000000", bold = TRUE)
)

# S3 method for class 'tbl_OCOverview'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  title = attr(x, "title"),
  spanner = attr(x, "spanner"),
  scenario_labels = NULL,
  row_groups = attr(x, "row_groups"),
  layout = attr(x, "layout"),
  highlight_style = list(fill = "#E2F0D9", color = "#000000", bold = TRUE)
)

# S3 method for class 'tbl_ProbSummary'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  digits = 3L
)

report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal")
)

# S3 method for class 'ToxicityScenarios'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  scenario_column_label = "Scenario",
  dose_labels = paste("Dose", x@dose_grid)
)

# S3 method for class 'tbl_ToxicityScenarios'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  digits = 3L,
  scenario_column_label = "Scenario",
  dose_labels = paste("Dose", unique(x$dose))
)

# S3 method for class 'list'
report_table(x, format = c("kable", "gt", "data.frame"), ...)

# S3 method for class 'transposed_report'
report_table(
  x,
  format = c("kable", "gt", "data.frame"),
  ...,
  column_widths = c("auto", "equal"),
  title = attr(x$display, "title"),
  highlight_style = list(fill = "#E2F0D9", color = "#000000", bold = TRUE)
)
```

## Arguments

- x:

  A reporting object, classed reporting tibble, or nonempty list of
  these.

- format:

  Renderer: `"kable"` (pipe markdown, the default) or `"gt"` (requires
  the suggested package `gt`), or `"data.frame"` for a flat display
  table with rounded strings and identifier metadata.

- ...:

  Arguments passed to the renderer, such as `caption` for kable.

- column_widths:

  Result-column sizing: `"auto"` (the default) keeps the renderer's
  automatic widths; `"equal"` gives result columns equal widths of 130
  pixels in `"gt"` output, leaving identifier columns flexible. Ignored
  for `"kable"` and `"data.frame"` output.

- digits:

  Non-negative number of decimal places used for display.

- title, spanner:

  Optional title and result-column heading, defaulting to stored
  metadata where available. Use `NULL` to remove a stored heading.

- scenario_labels, column_labels, probability_labels:

  Optional named display-label overrides.

- highlight_style:

  For overview, detail and transposed reports, a named list with `fill`,
  `color` (six-digit hexadecimal colours), and `bold`. Defaults to pale
  green fill and bold black text. Used by HTML/gt rendering; pipe
  markdown omits cell styling and data frames retain annotations in the
  `cell_annotations` attribute. These display coordinates include
  identifier columns. Source reports store semantic keys instead, in
  `cell_annotations`, the requested rules in `highlight`, and dose
  identity in `cell_metadata`. Preserve these attributes and cell
  identities when editing reports; arbitrary transformations that strip
  metadata lose highlighting.

- row_groups, layout:

  Grouping and layout overrides as in
  [`report_oc_overview()`](https://docs.crmpack.org/reference/report_oc_overview.md),
  defaulting to stored values. Changing layout only affects rendering.

- scenario_column_label:

  Heading for the scenario column in toxicity scenario tables. Defaults
  to `"Scenario"`.

- dose_labels:

  Character headings for toxicity scenario doses, in their displayed
  order. Defaults to `paste("Dose", unique(x$dose))`. For paginated
  tables, name the vector by dose so each page selects its own headings.

## Value

A `knitr_kable`, `gt_tbl`, or formatted data frame. For a list of
reporting tables, a `report_tables` list of rendered tables, displayed
consecutively by knitr. See
[`report_paginate()`](https://docs.crmpack.org/reference/report_paginate.md)
to split wide tables.

## Details

Bare reporting objects in R Markdown or Quarto use pipe markdown,
including for Word output. Standalone Word tables can also be saved
using `report_table(x, format = "gt") |> gt::gtsave("table.docx")`. This
requires `gt`, `rmarkdown`, and Pandoc. Cell styles from `tab_style()`
are HTML-specific; use
[`report_export()`](https://docs.crmpack.org/reference/report_export.md)
for editable Word or Excel exports preserving semantic highlights. Save
each rendered part separately when exporting a paginated table.

## Render Per-Dose Operating Characteristics

Render stored cells with doses as columns, statistics as rows and
scenarios as row groups. Pipe markdown repeats the scenario label in its
own column; gt uses native row groups. Reordering the skeleton preserves
configured order. Missing formatted cells display as an em dash;
existing cells keep their statistic's formatting for missing components.

## Render an Operating Characteristics Overview

Uses stored formatted cells without recalculating statistics. Reordering
the long tibble preserves the original configured row and scenario
order. Every retained statistic/scenario pair must occur exactly once.
Missing formatted cells render as an em dash. Literal scenario labels
can include spaces or match column names such as `label` without
affecting cell alignment.

## Render a Probability Summary Table

Display columns as `Dose`, interval ranges (for example `[0-0.2)`),
`Mean`, `SD`, and percentage quantiles (for example `2.5%`). The `gt`
renderer groups intervals under "Probability of true DLT rate in" and
quantiles under "Quantiles". Dose units are not assumed. The source
tibble retains its original column names and unrounded values; use
[`dplyr::rename()`](https://dplyr.tidyverse.org/reference/rename.html)
before rendering to customize individual labels.

## See also

[`report_paginate()`](https://docs.crmpack.org/reference/report_paginate.md),
[`gt::gtsave()`](https://gt.rstudio.com/reference/gtsave.html)

## Examples

``` r
truths <- ToxicityScenarios(dose_grid = c(5, 10), scenarios = list(Low = function(dose) dose / 20))
report_table(truths, scenario_column_label = "Setting",
  dose_labels = c("5 mg", "10 mg"))
#> 
#> 
#> |Setting |  5 mg| 10 mg|
#> |:-------|-----:|-----:|
#> |Low     | 0.250| 0.500|
```
