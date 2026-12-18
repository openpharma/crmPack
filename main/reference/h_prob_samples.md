# Evaluate Dose-toxicity Probability Samples

Evaluate Dose-toxicity Probability Samples

## Usage

``` r
h_prob_samples(samples, model, data, points = data@doseGrid)
```

## Arguments

- samples:

  A `Samples` object.

- model:

  A `GeneralModel` object with a scalar toxicity probability.

- data:

  A single-agent `Data` object.

- points:

  Numeric doses at which to evaluate the curves.

## Value

A matrix with samples in rows and doses in columns.
