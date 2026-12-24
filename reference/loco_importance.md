# LOCO Feature Importance Inference from a Minipatch Ensemble

Computes, for every feature, the LOCO importance estimate and confidence
interval of Gan, Zheng, and Allen (arXiv:2206.02088, Algorithm 1) from a
fitted \[fit_minipatch_ensemble()\]: the mean per-observation error
increase when the feature is occluded (LOO + LOCO ensemble prediction
versus LOO ensemble prediction), with a normal interval from the sample
variance, optionally widened by the paper's variance barrier for null
features.

## Usage

``` r
loco_importance(
  object,
  conf_level = 0.9,
  barrier = TRUE,
  barrier_c = 0.005,
  stability_pairs = 20,
  p_adjust = c("none", "bonferroni", "holm", "BH", "fdr"),
  seed = NULL
)
```

## Arguments

- object:

  A \`minipatch_ensemble\` object.

- conf_level:

  Confidence level for the two-sided intervals.

- barrier:

  Logical; apply the variance barrier (see
  \[fit_minipatch_ensemble()\]).

- barrier_c:

  Barrier constant; \`0.005\` in the paper.

- stability_pairs:

  Number of swapped-observation patch pairs used to estimate
  base-learner stability for the barrier (20 in the paper).

- p_adjust:

  Multiple-testing adjustment for the two-sided p-values (the paper uses
  Bonferroni in its figures).

- seed:

  Optional seed for the stability estimation.

## Value

A tibble with one row per feature: \`term\`, \`importance\`,
\`std_error\` (after the barrier floor, if applied), \`statistic\`,
\`p_value\`, \`p_adjusted\`, \`conf_low\`, \`conf_high\`, and
\`barrier_applied\`.

## References

Gan, L., Zheng, L., and Allen, G. I. (2022). LOCO Feature Importance
Inference without Data Splitting via Minipatch Ensembles.
arXiv:2206.02088.

## See also

\[fit_minipatch_ensemble()\], \[tune_minipatch_size()\]

## Examples

``` r
set.seed(1)
x <- matrix(rnorm(200 * 6), 200, 6)
y <- 2 * x[, 1] + rnorm(200)
ens <- fit_minipatch_ensemble(x, y, K = 500, seed = 1)
loco_importance(ens, conf_level = 0.9)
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
