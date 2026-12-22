# `LogisticNormal`

**\[stable\]**

`LogisticNormal` is the class for the usual logistic regression model
with a bivariate normal prior on the intercept and slope.

## Usage

``` r
LogisticNormal(mean, cov, ref_dose = 1)

.DefaultLogisticNormal()
```

## Arguments

- mean:

  (`numeric`)\
  the prior mean vector.

- cov:

  (`matrix`)\
  the prior covariance matrix. The precision matrix `prec` is internally
  calculated as an inverse of `cov`.

- ref_dose:

  (`number`)\
  the reference dose \\(x\*\\) (strictly positive number).

## Details

The covariate is the natural logarithm of the dose \\(x\\) divided by
the reference dose \\(x\*\\), i.e.: \$\$logit\[p(x)\] = alpha0 + alpha1
\* log(x/x\*),\$\$ where \\(p(x)\\) is the probability of observing a
DLT for a given dose \\(x\\). The prior \$\$(alpha0, alpha1) ~
Normal(mean, cov).\$\$

## Note

Typically, end users will not use the `.DefaultLogisticNormal()`
function.

## See also

[`ModelLogNormal`](https://docs.crmpack.org/reference/ModelLogNormal-class.md),
[`LogisticLogNormal`](https://docs.crmpack.org/reference/LogisticLogNormal-class.md),
[`LogisticLogNormalSub`](https://docs.crmpack.org/reference/LogisticLogNormalSub-class.md),
[`ProbitLogNormal`](https://docs.crmpack.org/reference/ProbitLogNormal-class.md),
[`ProbitLogNormalRel`](https://docs.crmpack.org/reference/ProbitLogNormalRel-class.md),
[`LogisticNormalMixture`](https://docs.crmpack.org/reference/LogisticNormalMixture-class.md).

## Examples

``` r
# Define the dose-grid.
empty_data <- Data(doseGrid = c(1, 3, 5, 10, 15, 20, 25, 40, 50, 80, 100))

my_model <- LogisticNormal(
  mean = c(-0.85, 1),
  cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2)
)

my_options <- McmcOptions(burnin = 10, step = 2, samples = 100)

samples <- mcmc(empty_data, my_model, my_options)
samples
#> An object of class "Samples"
#> Slot "data":
#> $alpha0
#>   [1] -1.34092490 -1.61147114 -2.27214086 -1.04158880 -0.62424346 -1.65379369
#>   [7] -0.52396566  0.11799386 -1.62229960  0.18530006 -0.64288793 -0.90635087
#>  [13] -1.49770031 -1.37184961 -0.56074408 -0.23026824 -0.25970328  1.18649629
#>  [19] -1.02533979  0.25275780 -1.80887257 -1.33222917 -0.44461993 -0.68145905
#>  [25] -0.54659341  0.72042553 -0.27111488  0.10918600 -1.29143744  0.48904215
#>  [31] -2.33450858 -0.70777188 -1.35008110 -1.38773261  1.06480985 -1.71599734
#>  [37] -2.45943536 -1.44079627 -1.84189178 -0.68254792 -1.23428118 -1.47873658
#>  [43] -1.57533843 -0.14591498 -0.87509635 -3.63581045 -0.62335482 -0.20127090
#>  [49] -1.28286248 -0.13348277 -2.04177490 -0.94951372 -0.51327657 -1.64754778
#>  [55] -2.45764029  0.32117743 -2.33231826  0.43210612 -0.87832381 -0.82044204
#>  [61]  1.23221404  2.52909447 -0.86466759 -1.30295531 -1.50470994 -1.72832174
#>  [67] -1.83845819  0.70141036 -0.44989856  0.32938382  0.16635024 -0.21990068
#>  [73] -0.40404369  0.10252618 -0.85819881 -0.66418826 -2.39328741 -1.32836047
#>  [79] -0.35735308 -1.39352777 -0.65702501  0.06021027 -0.03675776  0.85783130
#>  [85] -1.45457516 -0.68605949 -0.96913131 -1.72126833  0.14093240 -2.84415664
#>  [91] -0.94157063 -0.31063465 -2.12273532 -0.95829523 -0.15136789 -0.53042615
#>  [97] -1.18426373  0.63010776  0.49393111 -0.68441384
#> 
#> $alpha1
#>   [1] -0.06181037  2.00853776  1.28913382  2.20791438  0.94304519  2.74927179
#>   [7]  1.34539534  0.85088322  0.64835349  0.26915861  0.54627020  0.63392821
#>  [13]  1.96592303 -0.21141446  0.71899632 -0.04157902 -0.88150185  0.59645590
#>  [19]  3.03372283  1.35601745  1.07947997  1.52830666  1.62612655  1.01658167
#>  [25] -0.07893936  0.04035245  2.35587154  1.63387596  0.17113762 -1.27082322
#>  [31]  2.03660630  0.45125573  0.78750715  1.62482053 -0.71668089  2.18702479
#>  [37]  3.10796295  1.79429048  2.66630833 -0.76412849  3.88180267  1.54568336
#>  [43]  0.51090837  0.44772802  2.79047478  3.75401904 -1.35624747  1.04732958
#>  [49] -0.09405210  0.73465107  2.48055234  0.43769803  1.64156358  2.46512532
#>  [55]  1.11799468 -1.41259223  1.52338163 -0.43327325  1.30779212  0.79194326
#>  [61]  0.87743374 -1.74987728  2.27838707  3.21208809  1.03523431  0.99971265
#>  [67]  1.09617801  0.21677748 -0.04267770  0.11470856  2.47379930  0.55953814
#>  [73]  0.74245169  1.34289458  2.36195784  0.94142883  1.87370788  1.86115429
#>  [79]  1.58180910  2.69084513  1.54656320  2.42965771  0.66456970  0.25516548
#>  [85]  1.93558162  1.92756757  1.38672261  2.92785489  0.18167388  3.84236339
#>  [91]  0.75316847  0.07096311  0.45708551  0.30710497  2.02049407  0.89659192
#>  [97]  1.44221120  0.88108454 -1.83512016 -0.31387111
#> 
#> 
#> Slot "options":
#> An object of class "McmcOptions"
#> Slot "iterations":
#> [1] 210
#> 
#> Slot "burnin":
#> [1] 10
#> 
#> Slot "step":
#> [1] 2
#> 
#> Slot "rng_kind":
#> [1] NA
#> 
#> Slot "rng_seed":
#> [1] NA
#> 
#> 
```
