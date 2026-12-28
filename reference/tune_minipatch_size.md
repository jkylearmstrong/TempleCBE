# Tune Minipatch Sizes by Leave-One-Out Error

The paper's Algorithm 3: fit a minipatch ensemble at each candidate
\`(m_patch, n_patch)\` size, score it by leave-one-observation-out
prediction error, and keep the best. The paper shows LOCO intervals from
the selected ensemble remain asymptotically valid.

## Usage

``` r
tune_minipatch_size(
  x,
  y,
  candidates = NULL,
  K = 2000,
  task = NULL,
  learner = c("ridge", "tree", "custom"),
  fit_fun = NULL,
  predict_fun = NULL,
  lambda = 0.1,
  seed = NULL
)
```

## Arguments

- x, y, task, learner, fit_fun, predict_fun, lambda, seed:

  As in \[fit_minipatch_ensemble()\].

- candidates:

  A data frame with columns \`m_patch\` and \`n_patch\`, or a list of
  length-2 numeric vectors \`c(m_patch, n_patch)\`. Default: the paper's
  two regimes, \`(floor(sqrt(M)), floor(sqrt(N)))\` and \`(floor(M/2),
  floor(N^0.8))\`.

- K:

  Number of minipatches per candidate ensemble.

## Value

A list with \`best\` (the selected sizes), \`results\` (a tibble of
candidate sizes and LOO errors), and \`ensemble\` (the fitted
\`minipatch_ensemble\` at the selected size, ready for
\[loco_importance()\]).
