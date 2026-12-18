# Transpose a Reporting Table

Exchange displayed rows and columns before rendering with
[`report_table()`](https://docs.crmpack.org/reference/report_table.md).
The source object, including unrounded values and layout metadata, is
retained; transposing twice returns it unchanged. Statistics are not
recalculated.

## Usage

``` r
report_transpose(x, ...)
```

## Arguments

- x:

  Any reporting object accepted by
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md),
  or a nonempty list of such objects (including paginated tables).

- ...:

  Display arguments passed to
  [`report_table()`](https://docs.crmpack.org/reference/report_table.md),
  for example `digits` or label overrides, when capturing the original
  orientation.

## Value

A `transposed_report`, or a `report_tables` list for list inputs.

## Details

Transposition applies to a flat display table, independently of gt.
Multiple identifiers (for example scenario and statistic in detail
tables) are combined with `/` to label the new columns. Row sections and
column spanners are flattened; the original layout is recovered on
transposing twice. Duplicate display labels are permitted and kept
distinct internally. Transpose each page after
[`report_paginate()`](https://docs.crmpack.org/reference/report_paginate.md)
to keep those page boundaries.

## Examples

``` r
truths <- ToxicityScenarios(
  scenarios = list(Low = function(dose) dose / 10), dose_grid = 1:3
)
report_table(report_transpose(truths))
#> 
#> 
#> |Dose   |Low   |
#> |:------|:-----|
#> |Dose 1 |0.100 |
#> |Dose 2 |0.200 |
#> |Dose 3 |0.300 |
```
