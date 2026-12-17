# Minipatch Ensembles and LOCO Feature Importance Inference

Implements the LOCO-MP framework of Gan, Zheng, and Allen
(arXiv:2206.02088) for regression and classification: an ensemble of
base models, each trained on a random subsample of both observations (a
"minipatch" of size \`n_patch\`) and features (size \`m_patch\`), gives
leave-one-observation-out (LOO) and leave-one-covariate-out (LOCO)
predictions by averaging over the patches that exclude the observation
(and, for LOCO, the feature). The per-observation increase in prediction
error when feature \`j\` is occluded estimates its LOCO importance, with
a normal confidence interval from the sample variance of those increases
– no data splitting and no refitting. For penalized Cox models see
\[loco_mp_coxnet()\], which uses a related out-of-bag contrast with IPCW
Brier loss.

## Usage

``` r
fit_minipatch_ensemble(
  x,
  y,
  task = NULL,
  learner = c("ridge", "tree", "custom"),
  fit_fun = NULL,
  predict_fun = NULL,
  K = 2000,
  n_patch = NULL,
  m_patch = NULL,
  lambda = 0.1,
  seed = NULL
)

# S3 method for class 'minipatch_ensemble'
predict(object, newdata, ...)
```

## Arguments

- x:

  Numeric matrix or data frame of predictors (complete, finite).

- y:

  Response: numeric for regression; binary \`0\`/\`1\`, logical, or a
  two-level factor for classification.

- task:

  \`"regression"\` or \`"classification"\`. Inferred from \`y\` when
  \`NULL\` (factor/logical/two-valued 0-1 responses are classification).

- learner:

  Base learner trained on each minipatch: \`"ridge"\` (ridge regression,
  or ridge-penalized logistic regression for classification, fitted in
  closed form / by IRLS), \`"tree"\` (\[rpart::rpart()\], if installed),
  or \`"custom"\` with \`fit_fun\` and \`predict_fun\`.

- fit_fun, predict_fun:

  For \`learner = "custom"\`: \`fit_fun(x, y)\` is called with the
  minipatch predictor matrix and response and returns a model;
  \`predict_fun(model, newx)\` returns numeric predictions (for
  classification, the predicted probability of class 1).

- K:

  Number of minipatches.

- n_patch, m_patch:

  Minipatch sizes: observations and features per patch. Default
  \`floor(N^0.8)\` and \`floor(M/2)\`.

- lambda:

  Ridge penalty for \`learner = "ridge"\` (intercept unpenalized;
  predictors are not standardized, matching the paper's fixed small
  penalty on standardized-scale simulations).

- seed:

  Optional seed for the subsampling; the caller's RNG state is restored
  on exit.

- object:

  A \`minipatch_ensemble\` object.

- newdata:

  Numeric matrix or data frame with the training predictors.

- ...:

  Not used.

## Value

\`fit_minipatch_ensemble()\` returns an object of class
\`"minipatch_ensemble"\` with the patch memberships, the \`N x K\`
matrix of each patch model's predictions on the training data, LOO
predictions, and everything \[loco_importance()\] needs. \`predict()\`
averages all patch models on new data.

## Details

Defaults follow the paper's simulations: \`n_patch = floor(N^0.8)\`,
\`m_patch = floor(M/2)\`, and a large \`K\` (the paper uses 10,000
patches; the default here is 2,000, which is usually plenty for the
ridge learner). The error function is absolute error for regression and
\`1 - predicted probability of the observed class\` for classification,
as in the paper.

\*\*Vanishing variance.\*\* For a null feature the per-observation error
increases can have near-zero variance, making the plain interval
anti-conservative. With \`barrier = TRUE\` (default),
\`loco_importance()\` widens the interval using the paper's variance
barrier: the standard error is floored at \`barrier_c \* sqrt(n_patch \*
stability \* log(N) / N)\`, where \`stability\` estimates the base
learner's stability \`stb(m, n)\` by the paper's Algorithm 2 (refit
\`stability_pairs\` patches with one observation swapped and average the
squared prediction differences out of patch), and \`barrier_c = 0.005\`
as in the paper.

Note the target for a null feature is typically slightly negative, not
zero: patches without it have a higher signal density (the paper's
Theorem 1), so significance is read from the interval lying above 0.

\*\*Tuning.\*\* \[tune_minipatch_size()\] selects \`(m_patch, n_patch)\`
by leave-one-out prediction error over a candidate grid (the paper's
Algorithm 3); the paper shows the interval remains asymptotically valid
after this data-driven selection.

## References

Gan, L., Zheng, L., and Allen, G. I. (2022). LOCO Feature Importance
Inference without Data Splitting via Minipatch Ensembles.
arXiv:2206.02088.

## See also

\[loco_importance()\], \[tune_minipatch_size()\], \[loco_mp_coxnet()\]

## Examples

``` r
set.seed(1)
x <- matrix(rnorm(200 * 6), 200, 6)
y <- 2 * x[, 1] + rnorm(200)
ens <- fit_minipatch_ensemble(x, y, K = 500, seed = 1)
loco_importance(ens)
#> # A tibble: 6 × 9
#>   term  importance std_error statistic  p_value p_adjusted conf_low conf_high
#>   <chr>      <dbl>     <dbl>     <dbl>    <dbl>      <dbl>    <dbl>     <dbl>
#> 1 x1        0.576     0.0492     11.7  9.51e-32   9.51e-32   0.496     0.657 
#> 2 x3       -0.0724    0.0109     -6.67 2.64e-11   2.64e-11  -0.0903   -0.0545
#> 3 x2       -0.0747    0.0110     -6.80 1.01e-11   1.01e-11  -0.0927   -0.0566
#> 4 x6       -0.0798    0.0119     -6.73 1.67e-11   1.67e-11  -0.0993   -0.0603
#> 5 x5       -0.0949    0.0132     -7.17 7.42e-13   7.42e-13  -0.117    -0.0731
#> 6 x4       -0.0950    0.0147     -6.44 1.18e-10   1.18e-10  -0.119    -0.0707
#> # ℹ 1 more variable: barrier_applied <lgl>
```
