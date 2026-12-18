# Export an Editable Reporting Table

Write Word or Excel tables from the shared flat display representation,
preserving resolved cell highlighting without exporting HTML or CSS.

## Usage

``` r
report_export(
  x,
  file,
  highlight_style = list(fill = "#E2F0D9", color = "#000000", bold = TRUE),
  ...
)
```

## Arguments

- x:

  A reporting object accepted by
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md),
  or a nonempty list such as the result of
  [`report_paginate()`](https://docs.crmpack.org/reference/report_paginate.md).
  Transposed reports are supported.

- file:

  Destination with extension `.docx` or `.xlsx`.

- highlight_style:

  Named list of `fill`, `color` (six-digit hexadecimal colours), and
  `bold`; omitted entries use pale green, black and TRUE.

- ...:

  Display arguments passed to
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md),
  such as `layout`, `scenario_labels`, or `digits`.

## Value

The destination path, invisibly.

## Details

Word requires the suggested package `flextable`; Excel requires
`openxlsx2`. Identifiers and row groups appear as ordinary columns;
native gt spanners and footnotes are not transferred. Each list element
becomes a separate Word table or Excel sheet. Titles are retained. Excel
cells contain formatted display strings, including composite summaries;
this is an editable presentation export, not an export of raw numeric
analysis data. Use the source reporting tibble's `value` column for
unrounded data. Existing destination files are overwritten.

## Examples

``` r
if (FALSE) { # \dontrun{
report_export(overview, "overview.docx")
report_export(report_paginate(overview), "overview.xlsx")
} # }
```
