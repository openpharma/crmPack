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
#>  [1] 39.25293 39.25293 48.91176 48.91176 37.21337 44.56244 66.93040 49.64054
#>  [9] 49.64054 21.18538 36.29426 28.41089 28.41089 96.44089 40.42646 40.42646
#> [17] 52.30518 52.30518 52.30518 59.25519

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
#>    [1] 1.230952e+02 6.743656e+01 1.362937e+05 1.686227e+02 6.015847e+01
#>    [6] 7.136395e+01 5.461449e+01 5.544214e+01 5.705164e+01 4.086840e+02
#>   [11] 5.642108e+01 6.245355e+01 6.430112e+01 7.366051e+01 1.743555e+02
#>   [16] 8.832362e+01 1.027106e+02 8.167857e+01 5.890083e+01 9.590996e+01
#>   [21] 6.686190e+01 7.322355e+01 1.363432e+02 1.233388e+02 5.868173e+01
#>   [26] 6.561967e+01 5.651139e+01 6.163098e+01 6.463646e+01 7.108620e+01
#>   [31] 7.690576e+01 5.409356e+01 5.955235e+01 6.418859e+01 6.477568e+01
#>   [36] 6.589573e+01 1.178282e+02 6.107082e+02 6.306435e+01 6.097127e+01
#>   [41] 1.768183e+02 1.402234e+02 6.259210e+01 6.252234e+01 1.279569e+02
#>   [46] 5.847472e+01 3.297954e+02 6.328290e+01 3.327871e+02 2.316252e+02
#>   [51] 6.811369e+01 8.528900e+01 5.140995e+01 5.257634e+01 1.139226e+02
#>   [56] 6.611741e+01 9.074816e+01 6.805800e+01 6.302779e+01 5.714396e+01
#>   [61] 5.905035e+01 6.522594e+01 9.202861e+01 4.240362e+02 6.109371e+01
#>   [66] 5.659793e+01 4.905155e+01 6.064491e+01 2.427930e+02 9.818815e+01
#>   [71] 7.510671e+01 1.617250e+02 1.511732e+03 5.576134e+01 8.478427e+01
#>   [76] 1.110748e+02 6.903093e+01 5.462020e+01 8.144882e+01 7.137476e+01
#>   [81] 5.634052e+01 5.700438e+01 9.179817e+01 6.081016e+01 6.942433e+01
#>   [86] 7.046607e+01 5.329184e+01 5.836848e+01 5.615852e+01 9.132118e+01
#>   [91] 5.393413e+01 5.851665e+01 1.630918e+02 2.948372e+02 9.271764e+01
#>   [96] 7.004742e+02 5.517405e+01 6.181636e+01 6.173134e+01 6.624641e+01
#>  [101] 1.311298e+02 6.555223e+01 8.371041e+01 2.378545e+02 5.921054e+01
#>  [106] 8.758845e+01 5.900741e+01 8.566976e+01 7.585650e+01 6.016347e+01
#>  [111] 5.927664e+01 5.265761e+01 1.471385e+04 5.718146e+01 5.550121e+01
#>  [116] 9.451080e+01 8.110758e+01 5.746152e+01 8.659330e+01 1.103822e+02
#>  [121] 6.079361e+01 5.742295e+01 7.821689e+01 1.291546e+02 5.777111e+01
#>  [126] 5.063028e+01 1.222537e+02 6.906894e+01 7.157259e+01 6.665369e+01
#>  [131] 7.518950e+01 1.702668e+02 7.749364e+01 2.273902e+02 5.874986e+01
#>  [136] 6.771720e+01 6.708560e+01 6.463880e+01 6.708008e+01 9.237882e+01
#>  [141] 5.072551e+01 6.567316e+01 6.032568e+01 6.551825e+01 6.609215e+01
#>  [146] 5.516098e+01 8.475393e+01 6.831191e+01 2.023337e+02 1.375599e+02
#>  [151] 7.756335e+01 5.704720e+01 6.037251e+01 6.178546e+01 5.759216e+01
#>  [156] 6.034056e+01 8.763735e+01 9.464484e+01 1.294503e+02 6.979024e+01
#>  [161] 6.220249e+01 6.947748e+01 6.716159e+01 1.803128e+02 9.559424e+01
#>  [166] 6.377164e+01 5.816104e+01 6.508701e+01 7.087604e+01 6.981226e+01
#>  [171] 8.745128e+01 8.436030e+01 5.807731e+01 5.442472e+01 6.076782e+01
#>  [176] 6.053419e+01 5.630284e+01 6.237589e+01 6.887133e+01 5.917302e+01
#>  [181] 6.528174e+01 7.768278e+01 5.803196e+01 5.984921e+01 7.100206e+01
#>  [186] 8.325719e+01 5.573161e+01 9.383131e+01 6.260720e+01 6.138886e+01
#>  [191] 6.029216e+01 5.619987e+01 7.632749e+01 5.788618e+01 6.068234e+01
#>  [196] 8.821866e+01 4.630216e+02 6.031331e+01 1.339266e+02 6.783750e+01
#>  [201] 1.969908e+02 2.877070e+03 8.647635e+01 2.219653e+02 5.875275e+01
#>  [206] 7.619169e+01 7.731009e+01 6.965905e+01 5.693139e+01 7.696773e+01
#>  [211] 6.142863e+01 5.903913e+01 6.465895e+01 7.764805e+01 5.919442e+01
#>  [216] 6.008085e+01 6.807163e+01 6.256965e+01 6.327391e+01 8.616864e+01
#>  [221] 7.006417e+01 5.840854e+01 1.995956e+02 8.976183e+01 5.653125e+01
#>  [226] 8.520969e+01 6.816173e+01 9.509208e+01 7.137689e+01 6.254270e+01
#>  [231] 6.129805e+01 6.258785e+01 7.438302e+01 9.530540e+01 5.113958e+01
#>  [236] 5.632142e+01 6.368131e+01 1.077346e+02 9.709316e+01 6.717285e+01
#>  [241] 5.310759e+01 6.573902e+01 7.221995e+01 1.607993e+03 2.206985e+02
#>  [246] 5.759982e+01 6.732460e+01 6.519099e+01 8.661190e+01 5.983792e+01
#>  [251] 6.000143e+01 1.020184e+02 6.161222e+01 7.370290e+01 6.679945e+01
#>  [256] 6.688171e+01 6.009461e+01 5.895492e+01 6.017441e+02 1.365064e+03
#>  [261] 8.249667e+01 1.112347e+02 5.549150e+01 3.766688e+02 6.057721e+01
#>  [266] 5.777970e+01 6.231116e+01 8.269139e+01 5.548986e+01 5.464719e+01
#>  [271] 7.720782e+01 6.752966e+01 8.531524e+01 9.714669e+01 5.452882e+01
#>  [276] 7.633024e+01 5.679297e+01 2.503637e+02 6.557391e+01 7.075201e+01
#>  [281] 7.181626e+01 1.891817e+02 5.547285e+01 6.366028e+01 7.799119e+01
#>  [286] 8.388197e+01 5.799554e+01 4.059397e+02 1.307499e+02 6.384368e+02
#>  [291] 6.052479e+01 7.781296e+01 6.239081e+01 6.620932e+01 9.796262e+01
#>  [296] 1.079953e+02 6.275545e+01 5.584540e+01 7.089633e+01 7.220605e+01
#>  [301] 6.109541e+01 7.066485e+01 5.722663e+01 5.639602e+01 6.467170e+01
#>  [306] 5.370279e+01 5.630464e+01 5.800512e+01 1.336611e+02 5.505588e+01
#>  [311] 6.481898e+01 6.950900e+01 5.643872e+01 5.845205e+01 7.182714e+01
#>  [316] 6.130901e+01 6.884483e+01 7.142636e+01 3.856241e+02 3.159992e+02
#>  [321] 5.464255e+01 6.947400e+01 8.825138e+01 7.006019e+01 7.652461e+01
#>  [326] 9.356894e+01 7.495926e+01 5.805192e+01 7.662027e+01 5.490834e+01
#>  [331] 6.720099e+01 6.367247e+01 8.338782e+01 6.139084e+01 7.179793e+01
#>  [336] 3.812591e+02 9.868034e+01 6.767698e+01 2.184907e+02 6.143686e+01
#>  [341] 1.391997e+02 7.567672e+01 7.354216e+01 8.726268e+01 5.604745e+01
#>  [346] 5.992794e+01 7.263626e+01 6.955888e+01 6.184654e+01 6.231713e+01
#>  [351] 5.665733e+01 1.669196e+02 8.597704e+01 1.149870e+02 8.888931e+01
#>  [356] 9.133897e+01 1.527863e+02 9.591197e+01 9.057129e+01 6.658984e+01
#>  [361] 6.790126e+01 6.508606e+01 6.345750e+01 7.047452e+01 8.574037e+01
#>  [366] 6.271948e+01 5.896187e+01 5.452282e+01 6.244971e+01 6.078324e+01
#>  [371] 6.526742e+01 5.824535e+01 6.252502e+01 8.890626e+01 6.539864e+01
#>  [376] 7.387074e+01 5.805362e+01 6.422306e+01 6.347094e+01 6.085939e+01
#>  [381] 3.272792e+02 1.043023e+02 5.538844e+01 7.369118e+01 6.589837e+01
#>  [386] 6.541970e+01 6.484934e+01 5.886879e+01 5.554610e+01 7.359099e+01
#>  [391] 5.737285e+01 6.786167e+01 5.462155e+01 1.776608e+03 1.088065e+02
#>  [396] 6.638736e+01 6.405823e+01 5.947043e+01 6.646160e+01 5.663044e+01
#>  [401] 1.940243e+02 4.221649e+02 1.284105e+02 1.240526e+02 1.181410e+02
#>  [406] 4.656546e+01 1.098909e+02 5.086994e+02 7.467419e+01 7.229019e+01
#>  [411] 6.087811e+01 6.443375e+01 5.373036e+01 5.748868e+01 6.366419e+01
#>  [416] 7.768849e+01 6.230760e+01 6.906501e+01 8.646363e+01 6.207788e+01
#>  [421] 5.858296e+01 7.192189e+01 5.819499e+01 5.886691e+01 6.577818e+01
#>  [426] 6.706073e+01 6.073320e+01 6.967300e+01 3.163797e+02 2.675307e+02
#>  [431] 6.406154e+01 9.146557e+01 6.162775e+01 7.090620e+01 5.643893e+01
#>  [436] 1.033406e+02 5.162162e+01 7.095679e+01 6.315890e+01 6.909039e+01
#>  [441] 5.859395e+01 5.304622e+01 1.752662e+02 1.124768e+02 6.898350e+01
#>  [446] 6.326643e+01 5.938826e+01 5.418252e+01 1.142197e+02 9.930000e+03
#>  [451] 6.238269e+01 9.591106e+01 5.694185e+01 5.717197e+01 6.311522e+01
#>  [456] 5.872671e+01 5.599973e+01 5.648826e+01 7.365840e+01 6.911454e+01
#>  [461] 6.037339e+01 6.893403e+01 5.674382e+01 6.467515e+01 7.716885e+01
#>  [466] 8.918088e+01 7.517692e+01 1.164051e+02 1.083678e+02 1.078804e+02
#>  [471] 5.391743e+01 6.018495e+01 5.882156e+01 6.498401e+01 8.130499e+01
#>  [476] 7.387454e+01 7.431510e+01 8.476762e+01 1.122938e+02 6.107667e+01
#>  [481] 6.923380e+01 6.902507e+01 5.962332e+01 1.687296e+02 7.201311e+01
#>  [486] 5.656830e+01 6.679386e+01 5.666077e+01 7.558885e+01 5.729510e+01
#>  [491] 7.842637e+01 5.207844e+01 5.977592e+01 9.037427e+01 5.782788e+01
#>  [496] 6.539049e+01 6.900172e+01 1.000655e+02 5.718061e+01 1.666447e+02
#>  [501] 6.143602e+01 7.041253e+01 6.873566e+01 9.641123e+01 8.627676e+01
#>  [506] 5.884650e+01 5.793761e+01 1.040016e+03 5.534221e+01 7.199249e+01
#>  [511] 8.100188e+01 5.503088e+01 6.889855e+01 9.770507e+01 6.505063e+01
#>  [516] 6.183445e+01 2.404286e+02 1.413391e+02 5.910097e+01 1.047038e+02
#>  [521] 8.376835e+01 9.970804e+01 6.176657e+01 5.809511e+01 5.786060e+01
#>  [526] 6.597415e+01 6.834230e+01 7.263801e+01 5.094699e+01 8.056302e+01
#>  [531] 1.096527e+02 6.041457e+01 7.122402e+01 7.389921e+01 5.453628e+01
#>  [536] 6.395244e+01 6.161332e+01 5.970793e+01 5.888609e+01 1.159835e+02
#>  [541] 6.615172e+01 5.501806e+01 7.700512e+01 9.272511e+01 6.693036e+01
#>  [546] 6.064463e+01 7.334728e+01 6.305803e+01 5.453625e+01 9.699452e+01
#>  [551] 1.280444e+02 8.930812e+01 5.524255e+01 1.247537e+02 1.009352e+02
#>  [556] 9.170112e+01 6.622563e+01 4.669924e+01 9.193059e+01 5.156961e+01
#>  [561] 2.982397e+02 1.035579e+02 6.822010e+01 6.509701e+01 6.328483e+01
#>  [566] 6.044578e+01 6.957273e+01 7.735827e+01 1.221096e+02 4.102216e+11
#>  [571] 6.914347e+01 6.579377e+01 6.648874e+01 5.532010e+01 9.267508e+01
#>  [576] 1.663763e+02 7.614942e+01 8.505237e+01 7.095241e+01 5.850507e+01
#>  [581] 6.762227e+01 6.720133e+01 5.676923e+01 6.830204e+01 6.444656e+01
#>  [586] 7.204366e+01 1.030453e+02 5.836508e+01 7.223395e+01 5.240087e+01
#>  [591] 6.493017e+01 5.665354e+01 5.613289e+01 6.074025e+01 8.706444e+01
#>  [596] 1.149694e+02 7.363643e+01 6.792335e+01 6.749179e+01 6.169340e+01
#>  [601] 6.415595e+01 6.281970e+01 6.118359e+01 6.394251e+01 7.634206e+01
#>  [606] 6.761810e+01 1.170331e+02 5.540643e+01 6.619179e+01 6.856293e+01
#>  [611] 5.828303e+01 6.008526e+01 6.020207e+01 6.458899e+01 6.658801e+01
#>  [616] 6.365026e+01 2.003652e+02 6.079031e+01 7.081977e+01 6.755717e+01
#>  [621] 5.769711e+01 1.800390e+02 1.414996e+02 7.139387e+01 5.860690e+01
#>  [626] 6.551104e+01 6.866999e+01 3.313122e+02 7.841243e+01 6.708185e+01
#>  [631] 6.290677e+01 7.246480e+01 5.607650e+01 6.432901e+01 5.744203e+01
#>  [636] 6.736079e+01 6.920468e+01 5.286605e+01 7.811227e+02 6.301781e+01
#>  [641] 6.381828e+01 7.790909e+01 5.769464e+01 6.300774e+01 6.105200e+01
#>  [646] 7.080611e+01 6.412833e+01 6.514199e+01 2.902616e+02 5.702110e+01
#>  [651] 1.084209e+02 5.829619e+01 5.895837e+01 3.431617e+02 5.898706e+02
#>  [656] 7.290180e+01 6.088082e+01 1.691371e+02 1.076265e+02 6.759190e+01
#>  [661] 7.720311e+01 9.184177e+01 6.264614e+01 6.585181e+01 5.756215e+01
#>  [666] 6.488200e+01 7.761632e+01 2.007323e+02 1.335132e+02 7.746985e+01
#>  [671] 5.541668e+01 7.609705e+01 6.291030e+01 6.139893e+01 7.627535e+01
#>  [676] 7.446137e+01 6.393656e+01 7.222941e+01 5.699287e+01 5.979797e+01
#>  [681] 7.835340e+01 2.878450e+03 7.727992e+01 6.444857e+01 2.136892e+02
#>  [686] 6.844906e+01 5.588365e+01 9.679663e+02 1.601358e+02 8.650034e+01
#>  [691] 6.172941e+01 6.688953e+01 5.921431e+01 9.607610e+01 7.704806e+01
#>  [696] 6.925052e+01 9.320871e+01 6.153122e+01 5.535335e+01 7.892068e+01
#>  [701] 7.064943e+01 2.133686e+04 5.201512e+02 2.157585e+02 5.668308e+01
#>  [706] 6.166468e+01 6.742053e+01 6.343721e+01 1.169345e+02 7.895006e+01
#>  [711] 6.539397e+01 5.915995e+01 6.255107e+01 5.869095e+01 5.968812e+01
#>  [716] 7.134250e+01 6.631472e+01 7.980493e+01 6.871390e+01 5.744492e+01
#>  [721] 1.060445e+02 9.097779e+01 4.898495e+01 1.672481e+02 1.306176e+02
#>  [726] 5.914920e+01 9.484831e+01 7.541220e+01 6.149551e+01 1.328499e+02
#>  [731] 1.521583e+02 1.404718e+02 1.282545e+02 4.937949e+01 7.528790e+01
#>  [736] 5.185441e+01 7.297286e+01 5.844020e+01 6.108473e+01 6.508107e+01
#>  [741] 5.712587e+01 7.807159e+01 1.244761e+02 1.095724e+02 6.460299e+01
#>  [746] 8.094581e+01 5.413704e+01 6.233577e+01 7.071039e+01 6.961036e+01
#>  [751] 8.521192e+01 6.465536e+01 6.002058e+01 6.334675e+01 6.534262e+01
#>  [756] 6.273105e+01 5.985171e+01 5.473986e+01 1.113120e+02 9.020952e+01
#>  [761] 4.972478e+01 1.049678e+02 1.426838e+02 1.267606e+02 4.865600e+02
#>  [766] 2.733502e+02 6.507691e+01 1.375826e+02 5.306889e+01 6.314221e+01
#>  [771] 5.769102e+01 5.770785e+01 6.300658e+01 7.308261e+01 6.497096e+01
#>  [776] 7.715270e+02 8.100911e+02 7.287580e+01 5.919435e+01 5.950774e+01
#>  [781] 6.412763e+01 5.658459e+01 5.874983e+01 6.201458e+01 6.236356e+01
#>  [786] 5.991661e+01 6.830127e+01 6.715288e+01 1.483551e+02 5.435244e+01
#>  [791] 3.951540e+02 6.241969e+01 9.558941e+01 9.686588e+01 7.081765e+01
#>  [796] 1.132208e+02 6.621155e+01 5.562035e+01 7.788555e+01 6.685482e+01
#>  [801] 5.611323e+01 6.593638e+01 2.915630e+02 7.078041e+01 4.398407e+01
#>  [806] 3.530625e+02 7.714542e+01 8.504470e+01 5.598384e+01 7.137291e+01
#>  [811] 8.099636e+01 6.283809e+01 6.659140e+01 5.956592e+01 7.166048e+01
#>  [816] 9.514059e+01 6.243803e+01 6.535037e+01 6.535687e+01 9.718009e+01
#>  [821] 6.420632e+01 7.373916e+01 5.468225e+02 4.542186e+01 1.024249e+02
#>  [826] 9.798232e+01 5.312675e+01 6.086039e+01 6.544587e+01 6.007815e+01
#>  [831] 6.054766e+01 6.047482e+01 7.609796e+01 7.427836e+01 5.916018e+01
#>  [836] 6.144326e+01 9.916316e+01 7.891908e+01 7.184833e+01 6.162841e+01
#>  [841] 5.776377e+01 5.761633e+01 5.953326e+01 6.097513e+01 7.413837e+01
#>  [846] 6.328737e+01 6.516204e+01 5.115533e+01 5.707194e+01 6.011682e+01
#>  [851] 1.370518e+02 1.888142e+02 7.170571e+01 6.729254e+01 9.499823e+01
#>  [856] 9.525759e+02 6.421993e+01 6.073962e+01 2.038083e+02 9.504122e+01
#>  [861] 6.988645e+01 1.520138e+02 1.293909e+02 1.106240e+02 6.142693e+01
#>  [866] 6.285362e+01 1.175140e+02 8.620209e+01 6.564715e+01 6.635608e+01
#>  [871] 8.300027e+01 6.524420e+01 6.308027e+01 5.730376e+01 1.177880e+02
#>  [876] 9.228472e+01 8.423202e+01 8.872576e+01 5.597850e+01 8.197414e+01
#>  [881] 1.001020e+02 4.630860e+03 5.933810e+01 6.038331e+01 5.508580e+01
#>  [886] 5.912864e+01 9.782566e+01 5.900229e+01 7.420601e+01 7.024475e+01
#>  [891] 5.804715e+01 7.173031e+01 5.799914e+01 3.420369e+02 1.131294e+02
#>  [896] 6.481498e+01 6.945471e+01 6.255981e+01 6.396964e+01 5.967736e+01
#>  [901] 8.109823e+01 4.928848e+01 7.062120e+01 1.674270e+04 8.802286e+01
#>  [906] 6.437723e+01 5.922468e+01 1.452243e+02 2.257234e+02 6.304382e+01
#>  [911] 5.875127e+01 7.691643e+01 7.096346e+01 6.300435e+01 8.465967e+01
#>  [916] 6.461955e+01 6.817577e+01 8.403198e+01 6.618625e+01 5.953095e+01
#>  [921] 9.352818e+01 6.123538e+01 7.650281e+01 6.017111e+01 7.275817e+01
#>  [926] 6.064859e+01 5.750457e+01 1.204612e+02 8.665564e+02 6.021831e+03
#>  [931] 1.042285e+02 5.433714e+01 5.684128e+01 1.901159e+02 1.126185e+02
#>  [936] 7.994460e+01 7.041078e+02 5.713470e+01 5.550600e+01 8.152963e+01
#>  [941] 6.006138e+01 9.071146e+01 5.976155e+01 6.620733e+01 1.188391e+02
#>  [946] 9.649302e+01 5.263306e+01 6.750892e+01 7.559080e+01 7.680385e+01
#>  [951] 6.288785e+01 5.557059e+01 8.706750e+01 7.251350e+01 1.345999e+02
#>  [956] 1.128485e+02 5.927634e+01 5.210532e+01 5.505925e+01 6.666890e+01
#>  [961] 5.866299e+01 5.664323e+01 6.791365e+01 6.396092e+01 8.825478e+01
#>  [966] 1.225189e+02 5.906173e+01 6.496573e+01 8.799421e+01 5.860003e+01
#>  [971] 5.405705e+02 5.992259e+01 7.515117e+01 7.252214e+01 8.629698e+01
#>  [976] 1.111415e+02 5.287755e+01 6.089078e+01 5.750057e+01 6.802407e+01
#>  [981] 5.811936e+01 6.590289e+01 5.867448e+01 6.398049e+01 9.348684e+01
#>  [986] 5.443531e+01 1.171405e+02 2.186665e+02 8.351361e+01 6.130279e+01
#>  [991] 8.102556e+02 9.606218e+01 7.147910e+01 6.089084e+01 8.158405e+01
#>  [996] 5.483686e+01 6.705812e+01 7.446076e+01 5.909801e+01 5.558367e+01
```
