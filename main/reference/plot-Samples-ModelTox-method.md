# Plot the fitted dose-DLE curve using a [ModelTox](https://docs.crmpack.org/reference/ModelTox-class.md) class model with samples

Plot the fitted dose-DLE curve using a
[ModelTox](https://docs.crmpack.org/reference/ModelTox-class.md) class
model with samples

## Usage

``` r
# S4 method for class 'Samples,ModelTox'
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
  level = 0.95
)
```

## Arguments

- x:

  the [Samples](https://docs.crmpack.org/reference/Samples-class.md)
  object

- y:

  the [ModelTox](https://docs.crmpack.org/reference/ModelTox-class.md)
  model class object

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

## Value

This returns the
[`ggplot`](https://ggplot2.tidyverse.org/reference/ggplot.html) object
for the dose-DLE model fit

## Examples

``` r
## we need a data object with doses >= 1:
data <- Data(
  x = c(25, 50, 50, 75, 150, 200, 225, 300),
  y = c(0, 0, 0, 0, 1, 1, 1, 1),
  doseGrid = seq(from = 25, to = 300, by = 25)
)
#> Used default patient IDs!
#> Used best guess cohort indices!
## plot the dose-DLE curve with samples using the model from 'ModelTox'
## class e.g. 'LogisticIndepBeta' class model
## define the model (see LogisticIndepBeta example)
model <- LogisticIndepBeta(
  binDLE = c(1.05, 1.8),
  DLEweights = c(3, 3),
  DLEdose = c(25, 300),
  data = data
)
## define the samples obtained using the 'LogisticIndepGBeta' model

## Define options for MCMC
options <- McmcOptions(burnin = 100, step = 2, samples = 200)
## (see details in 'Samples' example) samples must be of 'Samples' class
samples <- mcmc(data = data, model = model, options = options)
## plot the fitted dose-DLE curve including the 95% credibility interval of the samples
## 'x' should be of 'Samples' class and 'y' of 'ModelTox' class
plot(x = samples, y = model, data = data)
```
