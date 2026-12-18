# Plotting dose-toxicity model fits

Plotting dose-toxicity model fits

## Usage

``` r
# S4 method for class 'Samples,GeneralModel'
plot(
  x,
  y,
  data,
  ...,
  xlab = "Dose level",
  ylab = "Probability of DLT [%]",
  showLegend = TRUE,
  statistic = c("mean", "median"),
  style = c("line", "ribbon"),
  ribbon_colour = "blue",
  level = 0.95,
  target = NULL,
  dose_scale = c("auto", "linear", "log"),
  axis_ticks = c("regular", "dosegrid")
)
```

## Arguments

- x:

  the [Samples](https://docs.crmpack.org/reference/Samples-class.md)
  object

- y:

  the
  [GeneralModel](https://docs.crmpack.org/reference/GeneralModel-class.md)
  object

- data:

  the [Data](https://docs.crmpack.org/reference/Data-class.md) object

- ...:

  Arguments passed to
  [`fit()`](https://docs.crmpack.org/reference/fit.md).

- xlab:

  the x axis label

- ylab:

  the y axis label

- showLegend:

  should the legend be shown? (default)

- statistic:

  Central estimate: mean (default) or median.

- style:

  Interval display: lines (default) or ribbons.

- ribbon_colour:

  Fill colour for credible interval ribbons (default blue).

- level:

  One or more distinct credible interval probabilities, strictly between
  zero and one.

- target:

  Optional target probability or increasing pair of probabilities. With
  `style = "ribbon"`, targets are black dashed lines included in the
  "Line" legend. With `style = "line"`, a single target is a blue line
  included in the "Type" legend and a target range is a shaded blue
  area.

- dose_scale:

  Dose-axis scale: `"auto"` (linear), `"linear"`, or `"log"`. Log
  scaling requires strictly positive doses.

- axis_ticks:

  Use `"regular"` positions selected by ggplot2 (default) or place ticks
  and grid lines at `"dosegrid"` values.

## Value

This returns the
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html) object
for the dose-toxicity model fit

## Examples

``` r
# nolint start

# Create some data
data <- Data(
  x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
  y = c(0, 0, 0, 0, 0, 0, 1, 0),
  cohort = c(0, 1, 2, 3, 4, 5, 5, 5),
  doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2))
)
#> Used default patient IDs!

# Initialize a model
model <- LogisticLogNormal(
  mean = c(-0.85, 1),
  cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
  ref_dose = 56
)

# Get posterior for all model parameters
options <- McmcOptions(burnin = 100, step = 2, samples = 2000)
set.seed(94)
samples <- mcmc(data, model, options)

# Plot the posterior mean  (and empirical 2.5 and 97.5 percentile)
# for the prob(DLT) by doses
plot(x = samples, y = model, data = data)


# Show multiple credible intervals as ribbons
plot(samples, model, data, style = "ribbon", level = c(0.8, 0.9, 0.95))


# nolint end
```
