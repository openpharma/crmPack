# Computing the Doses for a given independent variable, Model and Samples

**\[stable\]**

A function that computes the dose reaching a specific target value of a
given variable that dose depends on. The meaning of this variable
depends on the type of the model. For instance, for single agent dose
escalation model or pseudo DLE (dose-limiting events)/toxicity model,
this variable represents the a probability of the occurrence of a DLE.
For efficacy models, it represents expected efficacy. The doses are
computed based on the samples of the model parameters (samples).

## Usage

``` r
dose(x, model, samples, ...)

# S4 method for class 'numeric,LogisticNormal,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticLogNormal,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticLogNormalOrdinal,Samples'
dose(x, model, samples, grade)

# S4 method for class 'numeric,LogisticLogNormalSub,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,ProbitLogNormal,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,ProbitLogNormalRel,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticLogNormalGrouped,Samples'
dose(x, model, samples, group)

# S4 method for class 'numeric,LogisticKadane,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticKadaneBetaGamma,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticNormalMixture,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticNormalFixedMixture,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticLogNormalMixture,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,DualEndpoint,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticIndepBeta,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,LogisticIndepBeta,missing'
dose(x, model)

# S4 method for class 'numeric,Effloglog,missing'
dose(x, model)

# S4 method for class 'numeric,EffFlexi,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,OneParLogNormalPrior,Samples'
dose(x, model, samples)

# S4 method for class 'numeric,OneParExpPrior,Samples'
dose(x, model, samples)
```

## Arguments

- x:

  (`proportion` or `numeric`)\
  a value of an independent variable on which dose depends. The
  following recycling rule applies when `samples` is not missing:
  vectors of size 1 will be recycled to the size of the sample (i.e.
  `size(samples)`). Otherwise, `x` must have the same size as the
  sample.

- model:

  (`GeneralModel` or `ModelPseudo`)\
  the model.

- samples:

  (`Samples`)\
  the samples of model's parameters that will be used to compute the
  resulting doses. Can also be missing for some models.

- ...:

  model specific parameters when `samples` are not used.

- grade:

  (`integer`)\
  The toxicity grade for which probabilities are required

- group:

  (`character` or `factor`)\
  for
  [`LogisticLogNormalGrouped`](https://docs.crmpack.org/reference/LogisticLogNormalGrouped-class.md),
  indicating whether to calculate the dose for the `mono` or for the
  `combo` arm.

## Value

A `number` or `numeric` vector with the doses. If non-scalar `samples`
were used, then every element in the returned vector corresponds to one
element of a sample. Hence, in this case, the output vector is of the
same length as the sample vector. If scalar `samples` were used or no
`samples` were used, e.g. for pseudo DLE/toxicity `model`, then the
output is of the same length as the length of the `prob`.

## Details

The `dose()` function computes the doses corresponding to a value of a
given independent variable, using samples of the model parameter(s). If
you work with multivariate model parameters, then assume that your model
specific `dose()` method receives a samples matrix where the rows
correspond to the sampling index, i.e. the layout is then
`nSamples x dimParameter`.

## Methods (by class)

- `dose(x = numeric, model = LogisticNormal, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticLogNormal, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticLogNormalOrdinal, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

  In the case of a `LogisticLogNormalOrdinal` model, `dose` returns only
  the probability of toxicity at the given grade or higher

- `dose(x = numeric, model = LogisticLogNormalSub, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = ProbitLogNormal, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = ProbitLogNormalRel, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticLogNormalGrouped, samples = Samples)`:
  method for
  [`LogisticLogNormalGrouped`](https://docs.crmpack.org/reference/LogisticLogNormalGrouped-class.md)
  which needs `group` argument in addition.

- `dose(x = numeric, model = LogisticKadane, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticKadaneBetaGamma, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticNormalMixture, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticNormalFixedMixture, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticLogNormalMixture, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = DualEndpoint, samples = Samples)`: compute
  the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticIndepBeta, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`).

- `dose(x = numeric, model = LogisticIndepBeta, samples = missing)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLE (`x`). All model parameters (except `x`) should be
  present in the `model` object.

- `dose(x = numeric, model = Effloglog, samples = missing)`: compute the
  dose level reaching a specific target probability of the occurrence of
  a DLE (`x`). All model parameters (except `x`) should be present in
  the `model` object.

- `dose(x = numeric, model = EffFlexi, samples = Samples)`: compute the
  dose level reaching a specific target probability of the occurrence of
  a DLE (`x`). For this method `x` must be a scalar.

- `dose(x = numeric, model = OneParLogNormalPrior, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLT (`x`).

- `dose(x = numeric, model = OneParExpPrior, samples = Samples)`:
  compute the dose level reaching a specific target probability of the
  occurrence of a DLT (`x`).

## Note

The `dose()` and [`prob()`](https://docs.crmpack.org/reference/prob.md)
methods are the inverse of each other, for all `dose()` methods for
which its first argument, i.e. a given independent variable that dose
depends on, represents toxicity probability.

## See also

[`doseFunction()`](https://docs.crmpack.org/reference/doseFunction.md),
[`prob()`](https://docs.crmpack.org/reference/prob.md),
[`efficacy()`](https://docs.crmpack.org/reference/efficacy.md).

## Examples

``` r
# Create some data.
my_data <- Data(
  x = c(0.1, 0.5, 1.5, 3, 6, 10, 10, 10),
  y = c(0, 0, 0, 0, 0, 0, 1, 0),
  cohort = c(0, 1, 2, 3, 4, 5, 5, 5),
  doseGrid = c(0.1, 0.5, 1.5, 3, 6, seq(from = 10, to = 80, by = 2))
)
#> Used default patient IDs!

# Initialize a model, e.g. 'LogisticLogNormal'.
my_model <- LogisticLogNormal(
  mean = c(-0.85, 1),
  cov = matrix(c(1, -0.5, -0.5, 1), nrow = 2),
  ref_dose = 56
)

# Get samples from posterior.
my_options <- McmcOptions(burnin = 100, step = 2, samples = 20)
my_samples <- mcmc(data = my_data, model = my_model, options = my_options)

# Posterior for the dose achieving Prob(DLT) = 0.45.
dose(x = 0.45, model = my_model, samples = my_samples)
#>  [1] 742.40923 429.06259 297.52413  53.34050 100.05464 100.05464 208.48455
#>  [8] 208.48455 126.05534 126.05534 222.22630  86.75535  86.75535 111.85595
#> [15] 111.85595 111.85595  23.39111  41.95958  41.95958  41.95958

# Create data from the 'Data' (or 'DataDual') class.
dlt_data <- Data(
  x = c(25, 50, 25, 50, 75, 300, 250, 150),
  y = c(0, 0, 0, 0, 0, 1, 1, 0),
  doseGrid = seq(from = 25, to = 300, by = 25)
)
#> Used default patient IDs!
#> Used best guess cohort indices!

# Initialize a toxicity model using 'LogisticIndepBeta' model.
dlt_model <- LogisticIndepBeta(
  binDLE = c(1.05, 1.8),
  DLEweights = c(3, 3),
  DLEdose = c(25, 300),
  data = dlt_data
)

# Get samples from posterior.
dlt_sample <- mcmc(data = dlt_data, model = dlt_model, options = my_options)

# Posterior for the dose achieving Prob(DLT) = 0.45.
dose(x = 0.45, model = dlt_model, samples = dlt_sample)
#>  [1]     10.07613     10.07613     22.15191 850756.88704     48.50700
#>  [6]     48.50700     48.50700     72.06078     72.06078     72.06078
#> [11]   2590.71936    155.17055    155.17055    155.17055    212.47066
#> [16]    156.91934    234.83714    234.83714    196.82793     90.86247
dose(x = c(0.45, 0.6), model = dlt_model)
#> [1] 144.6624 247.7348
data_ordinal <- .DefaultDataOrdinal()
model <- .DefaultLogisticLogNormalOrdinal()
options <- .DefaultMcmcOptions()
samples <- mcmc(data_ordinal, model, options)

dose(0.25, model, samples, grade = 2L)
#>    [1]   193.70770   118.90266    56.10426    64.70024    71.99011   313.81286
#>    [7]    68.97362    63.56456   110.70189    65.98736   120.77716    70.48321
#>   [13]    56.82332    58.29930    58.21106   255.89739    65.66038    68.33083
#>   [19]    56.88827    88.65699    79.38643    66.03484    73.12139    55.91492
#>   [25]    64.00841    68.77103    65.26512    56.16721    64.07267    64.94726
#>   [31]    64.19978    83.69983    62.39055    52.97652    62.14325    68.44306
#>   [37]    69.67952    95.83560   190.16044    64.13028    62.15678    66.12215
#>   [43]    65.63348    60.84941    63.86348    61.74552    64.46146    67.20052
#>   [49]    66.24529    59.97847    59.64062    56.12815  1077.04853    79.49422
#>   [55]    61.94454   113.94568   129.82510    63.01520   148.79124   120.73460
#>   [61]    60.97889    62.59531    57.55578    63.62930    73.76663    57.17170
#>   [67]    63.44801    57.01981    56.33739    65.21950    64.42957    60.41185
#>   [73]    69.41409    66.58968    56.74970   189.79154    65.58196   102.34876
#>   [79]    60.49626    88.50694    76.33433   458.03314    44.21014    61.15072
#>   [85]   570.91487    69.37049    65.65527    63.49543    70.24685    47.99132
#>   [91]    79.80169    59.38517    81.13267    76.17318    55.41751    55.70402
#>   [97]    59.65723    61.79083    57.07682    62.36709    59.00070    62.01877
#>  [103]    66.50002    83.24830    79.76014    69.01232    59.13791    66.95016
#>  [109]    53.12556    56.21480    60.20851   218.08812    57.44187   350.14061
#>  [115]    59.44562    61.37852    68.45371    56.66165   124.29791    86.88011
#>  [121]    60.10118    74.28897    55.32711    54.62974    66.56404    69.36060
#>  [127]    62.38859    73.69488    55.46750    55.38060   175.09852  2173.02333
#>  [133]   264.31231    60.53095    56.34318    71.47781    79.23503    65.89687
#>  [139]    58.76265    60.02975   150.18777    61.33021    71.28239    90.44781
#>  [145]    62.89647    74.38218    62.54236   220.80858    42.76659    71.73466
#>  [151]    59.85309    64.72576   119.60672    75.18742    67.18214    95.60702
#>  [157]    64.19909    73.16697    90.65010    60.44863    77.54660    57.70425
#>  [163]    58.15474    56.44659    62.64582    57.34650    62.51089    67.18694
#>  [169]    63.47066    67.79840   100.85734   459.29303    57.76507    57.22062
#>  [175]    57.25976    76.69526    58.57097   119.03043    54.23881    64.35837
#>  [181]    97.67933    56.40261    62.97985    58.81098   918.43891    59.66144
#>  [187]    86.39946    65.28283    56.09854    87.44872    63.21222    97.12068
#>  [193]    59.87194    65.98311    62.81298    58.96934    57.02357    59.58663
#>  [199]    69.56685    56.39316    71.52408    54.02266    54.23633    63.18644
#>  [205]    57.69480    77.26383    61.21659    55.92830    97.75394    81.14487
#>  [211]    58.46291    61.11676    77.82335    63.12527    57.48380    58.55800
#>  [217]    63.11362    61.49468    75.41555    60.29646    52.49610    68.68548
#>  [223]    57.68896    63.70419    96.53997    58.08748    65.08105    59.63193
#>  [229]    58.46036   197.77110    56.21664    65.39849    68.38501    50.85134
#>  [235]   112.88603    64.09519    54.98235   214.13004    55.79108    63.13394
#>  [241]    65.39836    61.72990    58.65055    69.68632    61.43628    52.11712
#>  [247]    59.38396    57.13367    76.25569    65.36142    64.15458    69.06583
#>  [253]    64.69300    93.43133    96.21403    64.91507    68.63377    56.96941
#>  [259]    60.97891    55.56985    66.36078    57.71818    57.62245    62.73384
#>  [265]    54.12745   192.03682   398.69095   188.86603    53.09380    55.97840
#>  [271]    74.07983    59.07713    61.28798    56.06362    65.93169    50.90797
#>  [277]    66.20697    56.53265    70.00246    73.07737    59.65540    66.90336
#>  [283]    67.57206    60.34727    59.47122    64.49358    69.45446    69.27938
#>  [289]    56.84120    61.13209    53.61957    57.91235    62.98196    66.46567
#>  [295]    58.53675    60.28227    91.78048   106.33002    62.88563    72.33520
#>  [301]    56.22067    70.61959    70.39531    69.82365    85.75816    60.06930
#>  [307]  1339.87111    73.06316    58.49021    90.36715    59.60043    66.81293
#>  [313]    57.40349    61.48782   114.71581    59.65289    64.72056    51.74608
#>  [319]    76.91155    87.39702    74.47170    56.54308    59.32172    74.88044
#>  [325]    93.64302    55.64835    75.04482    62.48438 27867.05862    66.10087
#>  [331]    63.39601    66.80746    58.39925   219.16946    61.11498    55.24377
#>  [337]    58.88743    56.07837    64.67172    52.36224    64.03871    59.90795
#>  [343]    55.22516    75.14526    76.50121    56.89608   167.82297   100.24149
#>  [349]    71.42566    65.33686    59.41455    61.47820    78.39436   113.68064
#>  [355]    56.07573    77.60365    81.75944    62.67047    65.99474   220.19618
#>  [361]    73.10948   107.39510    70.91699    63.06195    61.24147    61.27803
#>  [367]    66.71911    68.49688    69.21633    71.05929    60.37023    60.74747
#>  [373]    85.42431    93.74350    51.52258   147.17886    58.92936   120.86457
#>  [379]    58.51306    55.10144    53.25261    53.52937    57.81981   154.97104
#>  [385]    79.44928    67.43922   196.32250    89.86973    72.96846    60.44149
#>  [391]    55.29008    52.05388    61.32836    55.90313    67.76917    77.64778
#>  [397]    55.39650    58.13493    67.59706    56.62877    61.96531   103.37199
#>  [403]    95.85138    68.12845    96.90485    59.06310    73.89620    64.25686
#>  [409]  1229.93783    59.67731    58.41008    80.43351    60.88295    60.77543
#>  [415]    67.04933   121.74067   163.29981    57.41893    56.52290    57.81404
#>  [421]    74.08019    58.26449    70.76495   139.83452   758.15886    57.11699
#>  [427]    92.71572    54.12333    71.28949   388.80597    51.93570    63.29159
#>  [433]    75.42698    73.09366    49.81493    74.22372    57.32912    76.17222
#>  [439]    88.02724    60.20835    59.54388    54.85152    74.25810    74.09120
#>  [445]    56.27106    56.16596    61.65178    82.96143    82.38499    58.77051
#>  [451]    61.43151    58.42049    73.10044    61.43194    57.09708    67.79414
#>  [457]    57.87142    63.45691    60.84039    60.49897    58.44847    59.02741
#>  [463]    60.22581    56.21655    65.25223    85.61039    71.63984    65.82859
#>  [469]    57.10265    60.44735    66.01953    58.79480    59.48764    74.37018
#>  [475]    62.29739    58.37387    69.38295    62.64282    54.63260    92.47592
#>  [481]    56.16098    78.21520   232.69127    60.39840    62.91689    55.76608
#>  [487]   104.18961    64.17380    78.97281   199.00610    67.76628    60.76236
#>  [493]    93.85736    55.68632    78.48155    61.74703   122.45500    62.13364
#>  [499]    53.81509    60.63922    71.29398    66.55411    62.67011    65.11918
#>  [505]   127.12487    57.41867    64.46227    90.26591    65.77275  1180.80589
#>  [511]    72.78086    75.52857    65.64848    58.57838    66.77334    64.35687
#>  [517]    64.69790    62.33356    56.45995    60.55100    60.67083    64.36234
#>  [523]    55.26665    64.77716   111.04509    54.66927    72.82946    57.23261
#>  [529]    66.48796    61.36265   361.98913    89.04965    65.36453    59.94418
#>  [535]    61.49201   128.10917    75.85677    83.59805    66.57427    58.78080
#>  [541]    71.31971   166.92698    65.77013    61.16948    68.72877    76.97074
#>  [547]    70.83051    66.71519    64.32948    55.34018   253.85862    76.18233
#>  [553]    78.68230   138.01489    64.52210    83.62740    98.98257    62.06643
#>  [559]    83.28572    61.10309    69.65413   109.59186    62.73389    71.60716
#>  [565]   900.18156    74.55283    57.66934    69.84555    57.36564    70.32832
#>  [571]    68.71410    65.15716    55.49393    65.40841    57.16366 18074.94199
#>  [577]    98.31164    68.47779   148.00745    67.17772    61.57655    81.06817
#>  [583]    58.19763    63.12775    60.66137    56.57902    59.26259    58.76526
#>  [589]    88.13971    78.20745    69.19568    58.62600    58.62435    71.13444
#>  [595]    94.95901    63.82332    60.09245   106.42700    56.55227    88.79179
#>  [601]    61.07566    69.05558    64.55859    81.55385    57.54512    65.41083
#>  [607]    54.52590    69.69647    56.73300    79.47102   276.63036    68.29615
#>  [613]    62.82780    84.08161   167.98678    77.26909    59.27634  1812.81880
#>  [619]    59.52946    63.95014    58.02048    99.48111  1199.28430   156.19750
#>  [625]  2791.91325    71.84468    55.64311    71.13289    59.98821    72.67872
#>  [631]    70.63105  5762.82209    59.43595   163.65737    55.66942    61.54688
#>  [637]    62.41124    56.86069    56.51292    70.34738    95.16105    60.63582
#>  [643]    63.11530    59.83628    62.91671    60.53765    58.69755   136.61588
#>  [649]    71.68500    57.97707    82.75245   158.65960    67.63517    58.97629
#>  [655]    65.86182    64.23040    71.87582    62.92164    93.12715    59.57203
#>  [661]    79.12434    74.85669    62.13327    72.02161    60.88428    86.60687
#>  [667]    66.52998    64.56803    58.21652    76.67767    49.36249    75.91490
#>  [673]   107.77135    51.39826    61.76074    57.95317    65.90241    69.98997
#>  [679]    65.74139    56.67863    61.69241    57.41486    87.76261    57.57511
#>  [685]   265.47303   114.16349    71.04812    72.71576   130.95023    65.66260
#>  [691]    69.31714   115.82821   178.39356    82.27624    62.28318    90.04064
#>  [697]    60.47395    43.15453    59.84663    68.56450    83.30208    76.15605
#>  [703]    60.42929    66.38536    79.78828    80.00548    57.88088    56.59510
#>  [709]    76.22030    61.64497    67.31319    65.70912    59.79084    61.11096
#>  [715]    59.48688    64.83343    56.39732    64.20760    67.35398    66.89403
#>  [721]    67.58778    60.64987    51.49797    68.35455    74.65851    69.75062
#>  [727]   120.60169    78.05311    59.54842    59.77954    83.48841    75.36215
#>  [733]    78.39375   136.53690   108.15879    74.04140    64.71317   229.70111
#>  [739]    79.12776    71.03752    70.51604    74.98015   154.12651    54.41610
#>  [745]    53.61007    62.93069    76.20564    69.73967    43.67073    55.92999
#>  [751]   945.20426 13158.24001   132.11022   148.21789    93.75155   111.86518
#>  [757]    49.79644    53.60081    60.59904    82.85516    58.30055    76.66087
#>  [763]    52.24623    69.82138    65.35865    68.51282    54.95326    65.08001
#>  [769]    58.51696    53.70423    61.72524    60.02525    95.62895    61.65989
#>  [775]    65.54435    66.04991 10435.14888    64.22187    93.27075    54.37822
#>  [781]    30.39432   147.31840    57.73787   164.53607    73.81763    62.82460
#>  [787]    77.79198    79.72159    64.54059   131.27779   179.54776   184.66331
#>  [793]    88.47890    62.93676    58.62799    98.58177   224.25505    59.11955
#>  [799]    69.98606   141.63874    61.92740    54.28741    58.68142    60.79677
#>  [805]    67.42560   131.14994    99.93777   142.98292   178.15067    58.81611
#>  [811]    60.86038    62.11952    61.04501    59.23038    60.15102    63.80558
#>  [817]    79.07495    95.86035    56.76276    77.95001    65.35844   196.68263
#>  [823]    61.89456   328.52587    50.22807   599.44119   288.54857   247.19584
#>  [829]   210.67108    62.31367    62.36036    56.60276   583.76638    77.70159
#>  [835]    80.49938    69.75984   139.56268    60.11062    74.22750    72.03790
#>  [841]    72.88930   171.41421    79.80748    72.22068    57.81095    61.57235
#>  [847]    58.54927   119.62983    78.89309    85.24128   132.12927    68.68815
#>  [853]    56.66976    57.89353    70.85056    67.28676    63.27288    76.34737
#>  [859]    59.97622    61.42789    63.54807   131.64089   114.13124    60.97455
#>  [865]    66.45054    60.41123    59.44176    59.22977    96.67933    59.28062
#>  [871]    71.77431    66.56143   125.84966    61.24241   229.50082    58.04361
#>  [877]    60.49840    92.71558    66.95746    59.59598    61.33007    58.54717
#>  [883]    78.13229   153.46417   101.19149    60.59007    68.92117    69.66294
#>  [889]    68.79113   139.50515    58.53260    71.68686    60.30542    79.34501
#>  [895]    61.05263    72.73537    96.29461    62.32067    64.70749    56.21273
#>  [901]   812.44591    56.55204    61.89537   441.91146    64.25297    72.14892
#>  [907]    59.03921    84.21173   101.51811   126.31122    60.78879    66.09074
#>  [913]    68.17282    57.19247    80.92839    71.69303    56.34543    56.19988
#>  [919]    59.74000    84.70850    85.52768    58.12233    62.87704    61.44688
#>  [925]    74.56568    79.47025    56.27167    71.21984    58.32224    85.24259
#>  [931]    66.59161    90.13120    57.07671    59.10609    74.76810    57.89404
#>  [937]    81.31683    63.60181    58.87062    56.20320    72.80649   128.24353
#>  [943]   172.22162    75.87625   167.14195    56.71233    91.79861    92.99173
#>  [949]    63.05755    71.43641    63.85081    54.24277   397.11908   173.96016
#>  [955]    63.40863    61.65045    94.73439    68.76410    62.40216    60.87398
#>  [961]    84.33054    85.42461   128.51612   101.45881    64.39551    61.60542
#>  [967]    70.33500    69.07911    73.70927    56.06421    57.02123    59.85512
#>  [973]   221.55611    79.67609    50.16694    51.49811    58.77396    59.39194
#>  [979]    60.06005    61.22633    83.14421    63.29142    56.95402    68.12044
#>  [985]   158.73071   123.02276    56.51254    67.58689    67.93892    94.24949
#>  [991]    65.76327    64.35457    60.54904    57.04153    54.80869    85.52390
#>  [997]    58.50597    60.93068    63.70444    64.65155
```
