# Plot Random Prior or Posterior Dose-toxicity Curves

Each curve uses the same sampled parameter vector at every dose.
Sampling is without replacement on a fine grid spanning the supplied
dose grid. Use [`set.seed()`](https://rdrr.io/r/base/Random.html) before
calling to reproduce the sampled curves.

## Usage

``` r
plot_prior_draws(
  samples,
  model,
  data,
  n = 100,
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("regular", "dosegrid")
)
```

## Arguments

- samples:

  A `Samples` object, from prior or posterior sampling.

- model:

  A single-agent `GeneralModel` with scalar toxicity probabilities.

- data:

  A `Data` object supplying the dose grid.

- n:

  Number of curves, no greater than the number of available samples.

- dose_scale:

  Dose-axis scale: `"auto"` (linear), `"linear"`, or `"log"`. Log
  scaling requires strictly positive doses.

- axis_ticks:

  Use `"regular"` positions selected by ggplot2 (default) or place ticks
  and grid lines at `"dosegrid"` values.

## Value

A `ggplot` object; probabilities are displayed on a percentage scale.
