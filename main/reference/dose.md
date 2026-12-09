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
#>  [1]  66.849820  55.302739  55.302739  55.302739  55.302739  28.941806
#>  [7]  29.428649  29.428649  29.428649  16.194789  41.920946   2.707293
#> [13]   1.391946  55.572986 123.394610  58.928454  44.670687  44.670687
#> [19]  95.854742  95.854742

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
#>    [1] 6.500083e+01 5.546920e+01 6.500803e+01 5.559580e+01 6.975310e+01
#>    [6] 5.521981e+01 9.569864e+01 5.668157e+01 5.693841e+01 6.625483e+01
#>   [11] 6.239409e+01 7.443493e+01 5.911177e+01 6.975896e+01 7.841692e+01
#>   [16] 2.018530e+03 8.624339e+01 6.917966e+01 5.632571e+01 6.598648e+01
#>   [21] 6.032965e+01 6.152910e+01 5.130868e+01 6.139727e+01 6.477279e+01
#>   [26] 7.019521e+01 8.078836e+01 4.941076e+02 1.872570e+02 1.431444e+02
#>   [31] 7.192502e+01 6.527577e+01 6.641106e+01 8.106444e+01 7.692468e+01
#>   [36] 5.827926e+01 5.792187e+01 4.183762e+01 6.699173e+01 6.809123e+01
#>   [41] 6.873470e+01 7.233689e+01 6.786271e+01 5.812277e+01 3.073109e+02
#>   [46] 1.044366e+04 7.043644e+01 6.510175e+01 6.281641e+01 6.060323e+01
#>   [51] 6.187824e+01 1.111933e+02 6.538692e+01 7.588752e+01 6.073633e+01
#>   [56] 6.736947e+01 6.814406e+01 1.185789e+02 1.062232e+03 1.266044e+02
#>   [61] 2.870076e+02 6.390924e+01 8.491982e+01 8.600329e+01 8.185654e+01
#>   [66] 5.819192e+01 8.143340e+01 8.025739e+01 6.171377e+01 6.555608e+01
#>   [71] 9.321760e+01 6.642458e+01 6.256523e+01 9.585955e+01 7.132343e+01
#>   [76] 8.331715e+01 5.484332e+01 7.347882e+01 6.082848e+01 7.459239e+01
#>   [81] 6.214065e+01 1.294204e+02 1.440754e+02 5.073495e+01 5.440297e+01
#>   [86] 1.333540e+03 9.183310e+01 7.263434e+01 4.977760e+01 6.254615e+01
#>   [91] 5.953066e+01 6.547246e+01 6.634696e+01 6.365180e+01 6.185444e+01
#>   [96] 6.572210e+01 5.663747e+01 6.794162e+01 7.619329e+01 6.212647e+01
#>  [101] 5.883072e+01 7.473163e+01 7.151818e+01 6.157892e+01 5.830196e+01
#>  [106] 1.040969e+02 5.332715e+01 9.801129e+01 5.175414e+01 5.908534e+01
#>  [111] 7.021092e+01 5.379089e+01 5.533594e+01 6.179235e+01 1.008738e+02
#>  [116] 6.410934e+01 7.784628e+01 5.627700e+01 8.027986e+01 5.657009e+01
#>  [121] 6.117853e+01 5.962713e+01 3.668745e+02 6.145221e+01 5.847511e+01
#>  [126] 6.278238e+01 5.982852e+01 6.254358e+01 1.283392e+02 8.203205e+01
#>  [131] 7.471803e+01 2.429658e+02 2.307591e+02 6.165495e+01 6.539313e+01
#>  [136] 5.987673e+01 6.855048e+03 5.977571e+01 9.662372e+01 1.494473e+02
#>  [141] 5.355896e+01 5.498700e+01 6.117499e+01 8.027838e+01 6.079023e+01
#>  [146] 8.638699e+01 7.668994e+01 5.564896e+01 5.170886e+01 6.544466e+01
#>  [151] 6.217808e+01 8.069163e+01 7.406126e+01 6.307849e+01 6.264520e+01
#>  [156] 1.524396e+02 6.415423e+01 6.707384e+01 6.630576e+01 6.021254e+01
#>  [161] 6.599100e+01 6.376395e+01 6.565501e+01 7.341735e+01 6.229548e+01
#>  [166] 5.766956e+01 6.694836e+01 5.905821e+01 5.639288e+01 5.998704e+01
#>  [171] 6.240549e+01 8.045390e+01 6.290342e+01 7.142696e+01 6.193927e+01
#>  [176] 5.404774e+01 6.456357e+01 6.412718e+01 1.376262e+02 1.006775e+02
#>  [181] 6.506553e+01 6.143151e+01 1.838373e+02 7.961726e+01 8.363474e+01
#>  [186] 5.818474e+01 6.467914e+01 7.087945e+01 6.576858e+01 7.079689e+01
#>  [191] 6.344678e+01 7.579694e+01 6.059487e+01 6.391455e+01 6.045695e+01
#>  [196] 2.109542e+02 6.339955e+01 7.227196e+01 6.203011e+01 6.489410e+01
#>  [201] 5.942744e+01 2.542417e+02 2.797544e+02 8.278223e+01 1.725601e+02
#>  [206] 5.678219e+01 6.439966e+01 8.661839e+01 7.876014e+01 1.239625e+02
#>  [211] 8.725273e+01 7.182625e+01 5.979809e+01 6.341019e+01 6.324117e+01
#>  [216] 6.885489e+01 7.109178e+01 6.513773e+01 1.584032e+02 7.280010e+01
#>  [221] 7.305158e+01 7.085719e+01 1.838917e+02 9.832233e+01 5.528600e+01
#>  [226] 1.057653e+02 7.709494e+01 5.283976e+01 6.561688e+01 9.196333e+01
#>  [231] 6.059776e+01 5.901310e+01 5.680703e+01 8.291804e+01 8.664932e+01
#>  [236] 6.413267e+01 6.525989e+01 5.458965e+01 5.603604e+01 7.252131e+01
#>  [241] 5.915353e+01 5.818436e+01 1.072711e+02 1.544513e+02 5.795223e+01
#>  [246] 8.371789e+01 5.826210e+01 6.786993e+01 5.268356e+01 6.729261e+01
#>  [251] 6.607628e+01 5.884000e+01 9.544349e+01 7.221324e+01 5.321581e+01
#>  [256] 5.758751e+03 1.914119e+03 1.195342e+02 1.007152e+02 6.055721e+01
#>  [261] 8.657831e+01 6.467951e+01 6.228699e+01 6.757132e+01 6.754894e+01
#>  [266] 9.239634e+01 7.753642e+01 1.938593e+02 7.037353e+01 5.325572e+01
#>  [271] 7.568813e+01 6.447938e+01 6.280262e+01 6.397206e+01 6.403476e+01
#>  [276] 9.150902e+01 9.639666e+01 1.102385e+02 6.465828e+01 6.545649e+01
#>  [281] 5.992701e+01 7.175806e+01 5.709358e+01 5.759988e+01 8.757542e+01
#>  [286] 1.072786e+02 8.845730e+01 9.366118e+01 6.991083e+01 7.321566e+01
#>  [291] 6.077643e+01 1.859883e+02 6.485788e+01 7.939802e+01 5.369096e+01
#>  [296] 5.468934e+01 6.076044e+01 5.717030e+01 5.476103e+01 5.440896e+01
#>  [301] 1.178986e+02 5.934054e+01 9.045243e+01 6.790890e+01 8.113346e+01
#>  [306] 1.951292e+02 6.049558e+01 7.013249e+01 9.957448e+01 1.644637e+02
#>  [311] 6.310272e+01 7.374060e+01 6.482926e+01 6.719232e+01 5.904452e+01
#>  [316] 7.418254e+01 7.272747e+01 6.138982e+01 7.433218e+01 9.391513e+01
#>  [321] 1.744115e+02 1.583043e+02 5.749558e+01 6.682198e+01 6.167207e+01
#>  [326] 5.913003e+01 6.923591e+01 2.557590e+02 5.274522e+01 5.906564e+01
#>  [331] 5.822533e+01 5.642111e+01 7.248255e+01 5.532900e+01 6.657201e+01
#>  [336] 6.604101e+01 6.112853e+01 5.864291e+01 7.545157e+01 6.992840e+01
#>  [341] 7.407293e+01 6.716150e+01 6.759722e+01 7.489766e+01 6.649388e+01
#>  [346] 6.475477e+01 5.843185e+01 6.626706e+01 8.977629e+01 5.823015e+01
#>  [351] 5.860821e+01 7.349588e+01 6.094205e+01 6.242043e+01 5.977160e+01
#>  [356] 5.940073e+01 6.324075e+01 5.946700e+01 5.527880e+01 6.382712e+01
#>  [361] 8.633937e+01 1.597354e+02 5.293824e+01 9.285858e+01 1.601329e+02
#>  [366] 9.454194e+01 7.985021e+01 1.095072e+02 7.219980e+01 5.903090e+01
#>  [371] 5.829297e+01 7.533252e+01 6.400445e+01 5.884610e+01 8.731146e+01
#>  [376] 4.926103e+01 6.098285e+01 1.033727e+02 6.428727e+01 6.676705e+01
#>  [381] 5.742967e+01 8.376259e+01 5.670646e+01 7.666522e+01 7.779098e+01
#>  [386] 2.235228e+02 6.034007e+01 6.044672e+01 7.036995e+01 6.292551e+01
#>  [391] 6.635637e+01 6.171224e+01 5.664167e+01 5.974753e+01 6.087876e+01
#>  [396] 6.660081e+01 5.947385e+01 8.809307e+01 6.119457e+01 5.641242e+01
#>  [401] 6.288625e+01 6.482349e+01 7.401703e+01 6.507626e+01 6.408453e+01
#>  [406] 1.617321e+02 6.141166e+01 5.238256e+01 6.137221e+01 5.870993e+01
#>  [411] 1.029737e+02 6.192789e+01 1.498452e+02 6.753586e+01 6.371446e+01
#>  [416] 5.920442e+01 1.299266e+02 7.356713e+01 6.036983e+01 2.558152e+02
#>  [421] 6.411292e+01 6.168280e+01 7.981456e+01 6.858837e+01 6.516201e+01
#>  [426] 6.916972e+01 5.882771e+01 1.190774e+02 4.338794e+02 1.597930e+04
#>  [431] 6.713760e+01 6.003466e+01 6.655830e+01 5.928402e+01 6.461415e+01
#>  [436] 1.291081e+02 7.306613e+01 6.623589e+01 6.348964e+01 8.311829e+01
#>  [441] 6.769644e+01 6.126117e+01 6.320135e+01 8.198231e+01 5.869956e+01
#>  [446] 6.188044e+01 6.130444e+01 6.310285e+01 5.910142e+01 9.300631e+01
#>  [451] 2.675886e+02 1.038318e+02 7.580283e+01 8.862610e+01 1.179012e+04
#>  [456] 7.943325e+01 1.242643e+08 1.825820e+02 5.742382e+01 9.007937e+01
#>  [461] 1.542985e+02 6.638733e+01 6.189586e+01 8.365904e+01 9.289141e+01
#>  [466] 1.184843e+02 2.600861e+02 7.919167e+02 5.970631e+01 7.405162e+01
#>  [471] 6.240917e+01 6.943929e+01 4.456356e+02 7.743746e+01 7.810268e+01
#>  [476] 5.585971e+01 6.893986e+01 6.472074e+01 5.370727e+01 5.730640e+01
#>  [481] 5.878734e+01 5.785195e+01 7.010269e+01 6.279538e+01 8.316857e+01
#>  [486] 8.106279e+01 5.811981e+01 9.647956e+01 6.598202e+01 5.511739e+01
#>  [491] 6.739156e+01 1.064436e+02 6.643046e+01 7.859771e+01 8.393183e+01
#>  [496] 6.397213e+01 9.102926e+01 4.922609e+01 2.645361e+02 6.212829e+01
#>  [501] 8.439850e+02 5.685186e+01 5.987162e+01 6.012366e+01 7.578170e+01
#>  [506] 6.434141e+01 5.869296e+01 8.503977e+01 5.870116e+01 5.424992e+01
#>  [511] 5.483207e+01 6.261358e+01 7.086131e+01 5.774917e+01 7.003127e+01
#>  [516] 1.180067e+02 1.194893e+04 8.809210e+01 1.927341e+02 5.784972e+01
#>  [521] 6.539832e+01 9.379958e+01 5.451052e+01 6.237268e+01 6.494882e+01
#>  [526] 7.636955e+01 6.015918e+01 6.166184e+01 6.370591e+01 6.619111e+01
#>  [531] 6.115406e+01 1.146038e+02 8.277390e+01 7.356603e+01 5.778686e+01
#>  [536] 6.009881e+01 9.401716e+01 1.001683e+02 1.553953e+02 6.483924e+01
#>  [541] 5.811001e+01 6.384931e+01 6.501622e+01 5.247412e+01 8.020936e+01
#>  [546] 5.632596e+01 5.824958e+01 9.538318e+01 6.708757e+01 5.851580e+01
#>  [551] 7.614229e+01 6.260548e+01 5.287802e+01 5.809068e+01 7.150766e+01
#>  [556] 1.247851e+02 9.318313e+01 8.426781e+01 7.159603e+01 4.951887e+01
#>  [561] 5.717457e+01 7.746656e+01 6.344279e+01 5.290779e+01 2.029319e+02
#>  [566] 2.239624e+02 6.569969e+01 1.114443e+02 1.280758e+02 1.107956e+02
#>  [571] 8.232641e+01 6.703110e+01 2.156804e+02 2.745602e+02 1.315918e+02
#>  [576] 7.064750e+01 5.228856e+01 8.520750e+01 7.545796e+01 6.754671e+01
#>  [581] 6.822081e+01 5.549111e+01 8.708323e+01 7.031173e+01 5.232208e+01
#>  [586] 4.194938e+03 5.918437e+01 7.207670e+01 1.199456e+02 8.646866e+01
#>  [591] 2.856079e+03 5.919474e+01 2.102126e+02 6.780551e+01 9.909227e+01
#>  [596] 6.351584e+01 7.068155e+01 5.800433e+01 6.040001e+01 1.332242e+02
#>  [601] 6.799553e+01 5.271746e+01 5.661456e+01 6.002646e+01 5.397702e+01
#>  [606] 1.032589e+02 4.812319e+01 6.094330e+01 6.703025e+01 7.187179e+01
#>  [611] 5.851644e+01 5.215953e+01 5.684333e+01 6.505287e+01 5.913152e+01
#>  [616] 6.447977e+01 8.894932e+01 5.553833e+01 6.184727e+01 8.572384e+01
#>  [621] 7.128887e+01 5.900005e+01 5.843402e+01 5.864691e+01 6.632696e+01
#>  [626] 8.235913e+01 6.002748e+01 1.452469e+02 5.462143e+01 1.491898e+02
#>  [631] 8.657085e+01 6.696960e+01 5.879678e+01 5.961596e+01 7.123039e+01
#>  [636] 6.129966e+01 6.454561e+01 5.870169e+01 7.430588e+01 1.332639e+02
#>  [641] 5.535712e+01 6.446720e+01 1.500444e+02 6.053944e+01 6.209903e+01
#>  [646] 5.988715e+01 1.085730e+02 5.673902e+01 1.000753e+02 6.842723e+01
#>  [651] 3.087065e+02 6.919210e+01 5.973753e+01 3.587189e+02 8.978305e+01
#>  [656] 7.004910e+01 8.622306e+01 7.401543e+01 8.432559e+01 5.997069e+01
#>  [661] 6.268734e+01 6.703031e+01 7.921736e+01 6.467600e+01 7.786967e+01
#>  [666] 5.518149e+01 3.923782e+02 5.982123e+01 9.287757e+01 9.404608e+01
#>  [671] 4.379667e+02 5.904203e+01 9.090067e+01 5.741915e+01 9.309580e+01
#>  [676] 2.947881e+02 6.657766e+01 6.383038e+01 6.769021e+01 8.071855e+01
#>  [681] 6.649103e+01 8.054306e+01 6.566018e+01 5.503049e+01 7.303722e+01
#>  [686] 1.496059e+02 5.738400e+01 5.981461e+01 6.444657e+01 5.839330e+01
#>  [691] 6.806254e+01 5.936263e+01 7.013064e+01 1.105950e+03 1.553859e+02
#>  [696] 6.006719e+01 6.190023e+01 6.612455e+01 6.582000e+01 1.303553e+02
#>  [701] 6.438562e+01 6.067679e+01 5.858567e+01 7.552106e+01 1.950635e+02
#>  [706] 5.609245e+01 6.713538e+01 1.801339e+02 6.022870e+01 7.691292e+01
#>  [711] 6.175620e+01 5.699203e+01 5.765221e+01 6.853047e+01 8.560919e+01
#>  [716] 6.012280e+01 6.830608e+01 8.605287e+01 6.626625e+01 1.780871e+02
#>  [721] 7.225685e+01 6.676665e+01 8.518739e+01 5.034021e+01 6.822669e+01
#>  [726] 8.282248e+01 7.631472e+01 1.119129e+02 6.058001e+01 5.957830e+01
#>  [731] 6.375884e+01 6.179921e+01 1.349052e+02 6.141635e+02 5.650555e+01
#>  [736] 5.965930e+01 7.176771e+01 5.751645e+01 6.513636e+01 6.070567e+01
#>  [741] 8.028373e+01 5.413922e+01 8.772216e+01 1.891480e+02 1.138521e+02
#>  [746] 6.269874e+01 7.257450e+01 5.935136e+01 6.170363e+01 5.946932e+01
#>  [751] 1.129924e+02 5.761631e+01 8.072248e+01 7.498706e+01 6.099321e+01
#>  [756] 1.254059e+02 6.328536e+01 7.903606e+01 6.223959e+01 5.641200e+01
#>  [761] 1.744174e+02 6.063499e+01 6.898156e+01 6.586562e+01 7.567189e+01
#>  [766] 3.302561e+02 9.306878e+01 3.022240e+04 7.582978e+01 6.460368e+01
#>  [771] 5.447484e+01 6.016295e+01 6.166511e+01 5.886287e+01 6.590912e+01
#>  [776] 6.384577e+01 5.698224e+01 6.331186e+01 5.952424e+01 8.086544e+01
#>  [781] 1.339753e+02 7.365055e+01 7.227848e+01 5.226655e+01 6.693833e+01
#>  [786] 5.558156e+01 5.767811e+01 6.639291e+01 5.987260e+01 5.764972e+01
#>  [791] 6.160600e+01 5.910100e+01 5.842318e+01 6.194919e+01 5.392985e+01
#>  [796] 6.213963e+01 6.722105e+01 6.752751e+01 8.188846e+01 1.000658e+02
#>  [801] 6.277020e+01 5.608745e+01 5.995396e+01 9.616355e+01 1.252948e+02
#>  [806] 6.412182e+01 6.950543e+01 5.343928e+01 6.471231e+01 7.461282e+01
#>  [811] 6.506877e+01 7.800617e+01 7.090630e+01 5.788124e+01 6.130011e+01
#>  [816] 1.801441e+02 5.561916e+01 7.243031e+01 1.481408e+02 5.848429e+01
#>  [821] 5.697141e+01 1.035858e+02 5.925513e+01 7.666763e+01 5.917130e+01
#>  [826] 7.514163e+01 7.256606e+01 5.482136e+01 1.160519e+02 6.893383e+01
#>  [831] 6.584642e+01 5.891237e+01 2.782130e+02 7.061342e+01 6.208338e+01
#>  [836] 8.314691e+01 5.345406e+01 6.747851e+01 6.524300e+01 6.522274e+01
#>  [841] 5.755564e+01 6.392263e+01 6.563714e+01 7.471870e+01 5.980668e+01
#>  [846] 1.330802e+02 5.903984e+01 8.822142e+01 6.665637e+01 1.110134e+02
#>  [851] 1.133755e+02 6.564789e+01 1.691250e+02 6.684478e+01 9.306381e+01
#>  [856] 1.463915e+02 6.317574e+01 6.080564e+01 5.859020e+01 5.865037e+01
#>  [861] 2.028775e+02 3.821631e+02 1.896119e+02 2.850446e+02 6.622713e+01
#>  [866] 6.342551e+01 7.292076e+01 6.176603e+01 8.902904e+01 5.606352e+01
#>  [871] 1.854627e+02 4.468443e+02 6.434218e+01 1.195274e+02 6.157712e+01
#>  [876] 6.417643e+01 6.049269e+01 6.655227e+01 7.355907e+01 5.788982e+01
#>  [881] 1.218427e+03 1.108186e+03 5.921507e+01 6.418584e+01 7.125150e+01
#>  [886] 8.076741e+01 7.543324e+01 5.711271e+01 5.597451e+01 6.457394e+01
#>  [891] 7.087417e+01 6.115099e+01 5.515473e+01 6.167601e+01 5.857593e+01
#>  [896] 6.375845e+01 6.204687e+01 8.044185e+01 8.100155e+01 8.217759e+01
#>  [901] 6.412355e+01 1.392208e+02 5.998052e+01 6.261299e+01 7.436871e+01
#>  [906] 1.114872e+02 5.538831e+01 6.221542e+01 7.914374e+01 8.089857e+01
#>  [911] 6.271119e+01 6.262285e+01 8.172227e+01 8.332091e+01 8.517735e+01
#>  [916] 5.795507e+01 7.259606e+01 1.764483e+02 1.302320e+02 5.834575e+01
#>  [921] 6.832567e+01 5.944694e+01 6.672537e+01 5.919037e+01 8.224963e+01
#>  [926] 1.157981e+02 5.262004e+01 6.183644e+01 9.187600e+01 5.694263e+01
#>  [931] 6.559624e+01 6.461740e+01 1.356998e+02 7.100988e+01 7.136761e+01
#>  [936] 5.806101e+01 6.737419e+01 6.459778e+01 8.165046e+01 1.182640e+02
#>  [941] 6.178818e+01 4.938236e+01 9.052229e+01 1.192178e+02 8.308286e+01
#>  [946] 6.085019e+01 5.938386e+01 6.388234e+01 6.826245e+01 8.434121e+01
#>  [951] 5.267468e+01 5.328846e+01 1.008700e+02 2.146760e+02 7.790574e+02
#>  [956] 4.596433e+01 4.943298e+01 2.624215e+02 1.144878e+02 6.634051e+01
#>  [961] 6.940083e+01 7.882813e+01 5.923437e+01 5.498762e+01 7.849821e+01
#>  [966] 5.561576e+01 6.023371e+01 6.205380e+01 6.367129e+01 6.166472e+01
#>  [971] 8.628130e+01 5.828837e+01 5.758922e+01 6.041584e+01 6.200878e+01
#>  [976] 6.141593e+01 6.071834e+01 9.251911e+01 7.597664e+01 8.386008e+01
#>  [981] 1.016321e+02 6.487266e+01 5.761838e+01 1.284171e+02 1.060863e+02
#>  [986] 5.379164e+01 7.062623e+01 5.932097e+01 7.321981e+01 6.440108e+01
#>  [991] 7.862157e+01 6.364773e+01 5.564472e+01 3.275481e+02 1.122348e+02
#>  [996] 6.345956e+01 5.978590e+02 6.320609e+01 6.071235e+01 6.128782e+01
```
