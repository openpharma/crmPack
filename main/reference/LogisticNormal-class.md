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
#>   [1] -0.97291635 -0.82471618  0.13923317 -1.07485930 -1.90080638 -2.55040859
#>   [7] -1.22035323 -0.72319943 -1.13631068 -0.63131795 -1.33861783 -0.96660345
#>  [13] -1.00870323 -2.31174900  0.45917131 -0.07943306 -0.73687853 -0.68454012
#>  [19] -0.49002161 -0.79320980 -2.07971572 -2.49077656 -2.87666494  0.06107802
#>  [25]  0.01184593 -0.92470025 -0.16686920 -1.67870763 -2.39908772 -2.15427816
#>  [31]  0.21201506 -1.33964096 -1.31802638 -2.02992313 -1.25732979 -0.03066912
#>  [37]  0.15247217 -1.42468875 -0.99710033 -1.08505679 -0.26034704 -2.30442756
#>  [43]  0.21563906 -1.03493011 -0.95928382 -1.00446169 -1.55978276  0.21296226
#>  [49] -2.15353284  0.51747068 -1.25841959 -1.62416360 -1.54860750  0.90532816
#>  [55] -0.36529358  1.80684164  0.39519945 -1.91569579 -0.66913630  0.07304248
#>  [61] -1.28741990  0.35775459 -0.75699770 -1.64403915 -1.03138530 -1.46772665
#>  [67] -0.88696177 -1.28030279 -0.62291448 -1.56935087  0.50873815 -1.60908240
#>  [73]  0.05496488 -0.68722647 -0.06466193  0.24266366 -0.65081698 -1.31555969
#>  [79] -1.01977739 -0.46840216 -0.52355806 -1.24088083 -1.90773622 -0.14111587
#>  [85] -1.74081747 -1.32332786 -1.80392841 -1.35296968 -0.41468266 -1.04482063
#>  [91]  0.36194495 -0.87821963 -1.20066270 -0.27385696 -1.26846924 -0.51694438
#>  [97] -0.07522433 -1.06044271 -0.25919556 -0.09396984
#> 
#> $alpha1
#>   [1]  1.099388868 -0.004115576  0.508143165  0.743483239  0.619580094
#>   [6]  1.813300763  0.537193210  1.521148931  0.591406785  0.780405210
#>  [11]  2.514037025  1.916915431  0.704838094  1.334158332  0.769322283
#>  [16]  0.623859728  0.793660299  1.986796436  0.361085881  0.057900426
#>  [21]  1.230759722  1.582571041  1.271860123  1.147898372  1.847470477
#>  [26]  1.252693664 -0.176743882  0.868814735  0.414399355  2.337953538
#>  [31]  0.554223923  1.502733306  0.832318999 -0.277607144  0.540967504
#>  [36]  0.545033243 -1.270412597  0.702912533  2.249825969  1.162893043
#>  [41] -0.530512908  2.154439205 -0.170109778 -0.149244163  0.127384359
#>  [46] -0.002053021  0.609402136  0.879175181  2.054223683 -0.542681852
#>  [51]  0.625550217  3.037750977  0.433798825  0.467115059  0.829063343
#>  [56] -0.134005973  0.694163352  1.381348505  0.529989888 -0.046579859
#>  [61]  1.596742500  0.506999950  0.959962499  0.858366787  0.041657008
#>  [66]  0.614965702  0.164035223  0.961620709  0.381425572  0.653756303
#>  [71]  0.438284971  0.787155888 -0.012016064  1.067161817  1.513905064
#>  [76]  0.331869698  1.577139946  1.847349770  1.389459934  1.551670531
#>  [81]  1.897005664 -0.566050076  1.002271238  0.905849416  1.431850782
#>  [86]  1.680727471  0.555641863 -0.481414383  2.185730838  3.020862535
#>  [91]  0.728119029  1.411575311  1.144175465  0.394343269  0.725024012
#>  [96]  1.220000100 -0.384915137  0.853031800  0.583606108  0.767782997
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
