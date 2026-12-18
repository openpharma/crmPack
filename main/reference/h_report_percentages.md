# Calculate Empirical Percentages

Calculate Empirical Percentages

## Usage

``` r
h_report_percentages(x, levels = sort(unique(x)))
```

## Arguments

- x:

  Numeric observations; missing values remain in the denominator.

- levels:

  Numeric values to include, including missing values if needed.

## Value

A tibble with dose, count, and percent columns.
