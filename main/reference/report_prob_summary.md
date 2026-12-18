# Summarize Prior or Posterior Toxicity Probabilities

Evaluate existing samples without rerunning MCMC. Intervals are
left-closed and right-open, except the last interval includes its upper
endpoint.

## Usage

``` r
report_prob_summary(
  samples,
  model,
  data,
  quantiles = c(0.025, 0.5, 0.975),
  mean = TRUE,
  sd = TRUE,
  intervals = NULL
)
```

## Arguments

- samples:

  A `Samples` object, from prior or posterior sampling.

- model:

  A single-agent `GeneralModel` with scalar toxicity probabilities.

- data:

  A `Data` object supplying the dose grid.

- quantiles:

  Unique quantile probabilities in `[0, 1]`; use
  [`numeric()`](https://rdrr.io/r/base/numeric.html) to omit quantiles.

- mean, sd:

  Logical flags selecting the mean and standard deviation.

- intervals:

  Optional strictly increasing interval boundaries in `[0, 1]`.

## Value

A `tbl_ProbSummary` tibble with one row per dose and unrounded mean, SD,
quantile and interval-probability columns as requested.
