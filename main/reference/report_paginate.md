# Split Wide Reporting Tables into Column Pages

Split stored table data without recomputing statistics. The table class,
raw values, headings and display labels are preserved on each part.
Parts render consecutively in R Markdown and Quarto; physical page
breaks depend on the output document and are not inserted by this
function.

## Usage

``` r
report_paginate(x, max_cols = 6L, keep = "label", ...)

# Default S3 method
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'ToxicityScenarios'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'DataScenario'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'tbl_OCOverview'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'tbl_OCDetail'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'tbl_ToxicityScenarios'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'tbl_ProbSummary'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'tbl_DataScenario'
report_paginate(x, max_cols = 6L, keep = "label", ...)

# S3 method for class 'tbl_DataScenarios'
report_paginate(x, max_cols = 6L, keep = "label", ...)
```

## Arguments

- x:

  A reporting tibble or a `ToxicityScenarios` or `DataScenario` object.

- max_cols:

  Maximum rendered columns per part, including repeated identifier
  columns. For detail tables, the scenario column counts even when gt
  renders it as a row group. A grouped overview also counts its Group
  identifier, whether rendered as a column or gt row sections.

- keep:

  Extra column keys to repeat on every part. The default `"label"`
  denotes the table's mandatory identifiers: statistic for an overview,
  scenario and statistic for detail, scenario for toxicity scenarios,
  dose for probability summaries, and scenario/arm/observed dose for
  data scenarios. Identifiers always repeat. Other keys are original
  scenario names for an overview, dose/SUM/STOP/MAX keys for detail,
  character doses for toxicity scenarios, or original column names for
  probability and data scenarios. For overviews with
  `layout = "scenarios"`, the identifier is scenario and other keys are
  statistic IDs instead of scenario names.

- ...:

  Further arguments passed to class-specific methods.

## Value

A nonempty `report_tables` list of classed reporting tibbles, each
accepted by
[`report_table()`](https://docs.crmpack.org/reference/report_table.md).
A table already within the limit yields one part. `max_cols` must fit
the repeated columns and at least one remaining column, if any.

## Details

This S3 generic dispatches on the reporting table class, as does
[`report_table()`](https://docs.crmpack.org/reference/report_table.md).
Methods for `ToxicityScenarios` and `DataScenario` delegate to the
corresponding tidy reporting table.

## Examples

``` r
truths <- ToxicityScenarios(dose_grid = 1:8, scenarios = list(Low = function(dose) dose / 20))
pages <- report_paginate(truths, max_cols = 4)
report_table(pages)
#> [[1]]
#> 
#> 
#> |Scenario | Dose 1| Dose 2| Dose 3|
#> |:--------|------:|------:|------:|
#> |Low      |  0.050|  0.100|  0.150|
#> 
#> [[2]]
#> 
#> 
#> |Scenario | Dose 4| Dose 5| Dose 6|
#> |:--------|------:|------:|------:|
#> |Low      |  0.200|  0.250|  0.300|
#> 
#> [[3]]
#> 
#> 
#> |Scenario | Dose 7| Dose 8|
#> |:--------|------:|------:|
#> |Low      |  0.350|  0.400|
#> 
#> attr(,"class")
#> [1] "report_tables" "list"         
```
