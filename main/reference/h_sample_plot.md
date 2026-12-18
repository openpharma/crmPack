# Draw posterior curve estimates and credible intervals

Draw posterior curve estimates and credible intervals

## Usage

``` r
h_sample_plot(
  plotData,
  level,
  style = c("line", "ribbon"),
  ribbon_colour = "blue",
  showLegend = TRUE,
  multiplier = 1,
  colour = "blue",
  point_grid = NULL,
  step = FALSE,
  target = NULL
)
```

## Arguments

- plotData:

  Summary returned by
  [`h_sample_summary()`](https://docs.crmpack.org/reference/h_sample_summary.md).

- level:

  Credible interval probabilities.

- style:

  Interval geometry.

- ribbon_colour:

  Ribbon fill colour.

- showLegend:

  Whether to display legends.

- multiplier:

  Scale factor for the response.

- colour:

  Curve colour.

- point_grid:

  Points at which to draw markers; NULL omits markers.

- step:

  Whether the curve is a step function.

- target:

  Optional target value or increasing pair of values, before scaling.

## Value

A ggplot object.
