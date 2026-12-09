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
#>   [1]  0.03522949 -0.68325926 -3.55785394 -1.14702452 -1.25259360  0.81086934
#>   [7] -1.78564707 -1.59955887 -1.12314383 -2.04550725  0.83694720 -1.40887612
#>  [13]  0.28155280 -0.42230661 -1.22270016 -3.47169092 -0.45201691 -0.21600884
#>  [19] -1.28687899 -1.08013354  0.53939333  1.08421694 -0.34220066 -0.38713577
#>  [25] -2.15636530 -1.01271516  0.12569086 -0.43180730 -1.06794107 -2.02466653
#>  [31]  0.19940587 -1.94227399 -0.96132574 -0.93398697  0.38420129  0.43277777
#>  [37] -0.58399241  0.55550271 -2.44720268  0.37436764 -1.61792861 -0.75893945
#>  [43] -0.71816463 -0.15300979 -1.01150831 -2.02523987 -0.81357585 -0.01945610
#>  [49] -1.77457130  0.35830093 -1.25131993 -1.02922387  0.37456329 -0.85140662
#>  [55] -1.93233516  1.24795888 -1.62172239  0.08311454 -0.44273306 -0.16829853
#>  [61] -1.36429443 -3.41005002 -0.39618000  1.94307995 -0.50997187 -0.77358610
#>  [67] -0.77204043 -1.50862380  0.76610415  0.02856781 -1.04389783 -1.84118845
#>  [73] -1.57995832  0.04794709 -0.70594361  0.87555013 -1.92565181 -0.74472709
#>  [79] -3.29756091 -0.66190415 -1.85002343 -1.40536772 -0.44741875 -1.67815207
#>  [85] -0.51965560 -2.66801951 -0.29271978  0.10735460  0.19163168 -0.44735345
#>  [91] -2.55575682 -1.00618267  0.18656779 -2.63116185 -1.59501683  0.25523205
#>  [97] -1.65722238 -0.99945359 -0.05155383  0.56157983
#> 
#> $alpha1
#>   [1]  1.43409603  1.59009083  2.20327416  1.61045453  2.05222987 -0.17956037
#>   [7]  1.86060975 -0.12541196 -0.21152568  2.70772731 -0.56700430  0.78221476
#>  [13]  1.26078481  2.71250230  0.56062329  2.17621892  0.21617929  1.70148611
#>  [19]  1.56230545  1.28376504  1.00340244 -1.98020048  1.78339630  1.63479791
#>  [25]  0.92813970  0.36821755  0.03952671  1.32244859  0.74717564  2.28395849
#>  [31]  1.17904391  2.94138918  1.57716963  2.24997301 -0.31300919  0.34057900
#>  [37]  1.04017588  0.23019994  1.01381569  0.02180145  0.80519191  1.24337859
#>  [43] -0.15079227  1.11354034  1.83732029  2.73068275  1.23271865  0.09772671
#>  [49]  3.10054284  1.29621171  0.93621844  0.68828169 -1.29698808  1.10623124
#>  [55]  2.78952123  0.61604251  1.68601222 -0.33991366 -0.01626857  1.49512232
#>  [61]  0.45043770  1.70755345  1.26294823 -0.77541700  1.30456079  2.42137304
#>  [67]  0.37205034  0.34463363  1.72637003 -0.07876962  1.36110047  2.00057149
#>  [73]  2.15822674 -0.11775238 -0.13529416  0.99043754  1.68792019  1.41757886
#>  [79]  2.32728966  0.59938496  2.41845002 -0.24804366 -0.01109670  1.99535429
#>  [85]  1.58729187  2.12484245  2.36198908  1.31001897 -0.27399008  0.90354324
#>  [91]  3.06083776 -0.34718911  1.43489105  2.54464753  1.78133776  0.46738547
#>  [97]  1.35075185  1.82486936  0.55892245 -0.05859042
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
