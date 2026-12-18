# Summarize posterior draws at curve points

Summarize posterior draws at curve points

## Usage

``` r
h_sample_summary(
  samples,
  points,
  quantiles,
  middle = mean,
  point_name = "dose"
)
```

## Arguments

- samples:

  Matrix with draws in rows and curve points in columns.

- points:

  Numeric curve points.

- quantiles:

  A probability pair or a two-column matrix of pairs.

- middle:

  Function computing the central estimate.

- point_name:

  Name of the curve coordinate column.

## Value

A data frame with a coordinate column and posterior summaries.
