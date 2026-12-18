# Evaluate and summarize a sampled dose-response curve

Evaluate and summarize a sampled dose-response curve

## Usage

``` r
h_sample_fit(object, model, points, quantiles, middle, response, ...)
```

## Arguments

- object:

  Posterior samples.

- model:

  Dose-response model.

- points:

  Doses at which to evaluate the curve.

- quantiles:

  Quantile pairs passed to
  [`h_sample_summary()`](https://docs.crmpack.org/reference/h_sample_summary.md).

- middle:

  Central estimate function.

- response:

  Function evaluating the sampled response at a dose.

- ...:

  Arguments passed to the response function.

## Value

A data frame of posterior curve summaries.
