# Define an Operating Characteristic

Statistics contain calculation and display instructions, independently
of a table renderer. Functions receive the original simulations, their
cached summary, and the scenario name. They must not rerun simulation or
MCMC.

## Usage

``` r
OCStat(label, fun, format = "%.1f", dose_rows = FALSE)
```

## Arguments

- label:

  A nonempty row label. For multiple rows it prefixes each name.

- fun:

  Function with arguments `sims`, `summary`, `scenario`, returning a
  numeric vector for one cell, or a uniquely named list of numeric
  vectors for multiple rows. A vector can hold, for example, a mean and
  SD.

- format:

  A [`sprintf()`](https://rdrr.io/r/base/sprintf.html) format string, or
  a function taking a numeric vector and returning one character string
  per cell. A string is applied using the vector elements as successive
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html) arguments.

- dose_rows:

  Logical flag indicating dose-indexed results. With TRUE, `fun` must
  return a named list keyed by `as.character(dose)` for doses on the
  scenario's grid; omitted doses remain missing. An optional `"none"`
  row denotes no recommendation in overview tables. Entirely missing
  numeric results are also allowed for unavailable statistics. This flag
  enables `"target_dose"` highlighting; `"highest"` and `"lowest"` do
  not require it.

## Value

An `OCStat` S3 object with components `label`, `fun`, `format`, and
`dose_rows`.

## Examples

``` r
OCStat("Mean number of patients", function(sims, summary, scenario) {
  mean(summary@n_obs)
}, format = "%.1f")
#> $label
#> [1] "Mean number of patients"
#> 
#> $fun
#> function (sims, summary, scenario) 
#> {
#>     mean(summary@n_obs)
#> }
#> <environment: 0x55eda8fa81d0>
#> 
#> $format
#> [1] "%.1f"
#> 
#> $dose_rows
#> [1] FALSE
#> 
#> attr(,"class")
#> [1] "OCStat"
OCStat("Patients, mean (SD)", function(sims, summary, scenario) {
  c(mean(summary@n_obs), sd(summary@n_obs))
}, format = "%.1f (%.1f)")
#> $label
#> [1] "Patients, mean (SD)"
#> 
#> $fun
#> function (sims, summary, scenario) 
#> {
#>     c(mean(summary@n_obs), sd(summary@n_obs))
#> }
#> <environment: 0x55eda8fa81d0>
#> 
#> $format
#> [1] "%.1f (%.1f)"
#> 
#> $dose_rows
#> [1] FALSE
#> 
#> attr(,"class")
#> [1] "OCStat"
```
