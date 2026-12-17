# Minipatch Ensembles and LOCO Feature Importance

## Overview

[`fit_minipatch_ensemble()`](https://jkylearmstrong.github.io/TempleCBE/reference/fit_minipatch_ensemble.md),
[`loco_importance()`](https://jkylearmstrong.github.io/TempleCBE/reference/loco_importance.md),
and
[`tune_minipatch_size()`](https://jkylearmstrong.github.io/TempleCBE/reference/tune_minipatch_size.md)
implement the **LOCO-MP** framework of Gan, Zheng, and Allen (2022,
[arXiv:2206.02088](https://arxiv.org/abs/2206.02088)) for model-agnostic
Leave-One-Covariate-Out (LOCO) feature importance inference without data
splitting or refitting:

1.  **Minipatch ensemble
    ([`fit_minipatch_ensemble()`](https://jkylearmstrong.github.io/TempleCBE/reference/fit_minipatch_ensemble.md)):**
    Trains $`K`$ base learners, each on a random subsample of
    $`n_{\text{patch}} = \lfloor N^{0.8} \rfloor`$ observations and
    $`m_{\text{patch}} = \lfloor M / 2 \rfloor`$ features.
2.  **LOO & LOCO inference
    ([`loco_importance()`](https://jkylearmstrong.github.io/TempleCBE/reference/loco_importance.md)):**
    For each observation $`i`$, the leave-one-out (LOO) prediction
    averages patches excluding $`i`$, and the leave-one-covariate-out
    (LOCO) prediction averages patches excluding both $`i`$ and feature
    $`j`$. Normal confidence intervals are formed from the sample
    variance of the per-observation error increases, floored by the
    paper’s stability-based variance barrier for null features
    (`barrier = TRUE`).
3.  **Data-driven tuning
    ([`tune_minipatch_size()`](https://jkylearmstrong.github.io/TempleCBE/reference/tune_minipatch_size.md)):**
    Selects $`(m_{\text{patch}}, n_{\text{patch}})`$ by LOO prediction
    error (Algorithm 3).

## Quick Live Example

A small regression example ($`N = 300`$, $`M = 10`$, $`K = 600`$) with
two true signals ($`x_1, x_2`$) and eight null features
($`x_3, \dots, x_{10}`$):

``` r

library(TempleCBE)
library(ggplot2)

set.seed(42)
n <- 300
x <- matrix(rnorm(n * 10), n, 10)
colnames(x) <- paste0("x", 1:10)
y <- 3 * x[, 1] + 2 * x[, 2] + rnorm(n)

ens <- fit_minipatch_ensemble(x, y, K = 600, seed = 1)
ens
#> <minipatch_ensemble> regression, learner = ridge
#>   N = 300  M = 10  K = 600  n_patch = 95  m_patch = 5 
#>   Leave-one-out error: 1.653
```

``` r

imp <- loco_importance(ens, conf_level = 0.9, seed = 2)
knitr::kable(imp, digits = 4)
```

| term | importance | std_error | statistic | p_value | p_adjusted | conf_low | conf_high | barrier_applied |
|:---|---:|---:|---:|---:|---:|---:|---:|:---|
| x1 | 0.9638 | 0.0640 | 15.0690 | 0 | 0 | 0.8586 | 1.0690 | FALSE |
| x2 | 0.4277 | 0.0522 | 8.1861 | 0 | 0 | 0.3417 | 0.5136 | FALSE |
| x9 | -0.1024 | 0.0074 | -13.7805 | 0 | 0 | -0.1146 | -0.0902 | FALSE |
| x8 | -0.1055 | 0.0124 | -8.5097 | 0 | 0 | -0.1258 | -0.0851 | FALSE |
| x6 | -0.1058 | 0.0081 | -13.0312 | 0 | 0 | -0.1192 | -0.0925 | FALSE |
| x4 | -0.1259 | 0.0108 | -11.6608 | 0 | 0 | -0.1436 | -0.1081 | FALSE |
| x10 | -0.1334 | 0.0099 | -13.4540 | 0 | 0 | -0.1497 | -0.1171 | FALSE |
| x5 | -0.1552 | 0.0105 | -14.8110 | 0 | 0 | -0.1724 | -0.1379 | FALSE |
| x7 | -0.1685 | 0.0108 | -15.6206 | 0 | 0 | -0.1862 | -0.1508 | FALSE |
| x3 | -0.2157 | 0.0142 | -15.2178 | 0 | 0 | -0.2390 | -0.1923 | FALSE |

Notice that $`x_1`$ and $`x_2`$ have 90% intervals strictly above $`0`$,
while null features sit slightly below $`0`$ (Theorem 1 of Gan, Zheng,
and Allen: occluding a null feature raises the signal density of the
remaining patches).

``` r

imp$term <- factor(imp$term, levels = rev(imp$term))
ggplot(imp, aes(x = importance, y = term, xmin = conf_low, xmax = conf_high)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  geom_errorbarh(height = 0.25) +
  geom_point(size = 2) +
  labs(x = "LOCO importance (90% CI)", y = NULL) +
  theme_minimal()
#> Warning: `geom_errorbarh()` was deprecated in ggplot2 4.0.0.
#> ℹ Please use the `orientation` argument of `geom_errorbar()` instead.
#> `height` was translated to `width`.
```

![](minipatch_loco_files/figure-html/fig-live-intervals-1.png)

Figure 1: Estimated LOCO importance and 90% confidence intervals for the
live example.

We can also tune $`(m_{\text{patch}}, n_{\text{patch}})`$ across
candidate patch sizes using
[`tune_minipatch_size()`](https://jkylearmstrong.github.io/TempleCBE/reference/tune_minipatch_size.md):

``` r

tuned <- tune_minipatch_size(x, y, K = 300, seed = 8)
tuned$best
#> m_patch n_patch 
#>       5      95
knitr::kable(tuned$results, digits = 4)
```

| m_patch | n_patch | loo_error |
|--------:|--------:|----------:|
|       3 |      17 |    2.2160 |
|       5 |      95 |    1.6624 |

## Replication of Gan, Zheng & Allen (Section 4.1)

To verify that our implementation reproduces the empirical properties
reported in Section 4.1 of Gan, Zheng, and Allen (2022),
`inst/scripts/replicate_minipatch_loco.R` benchmarks
[`fit_minipatch_ensemble()`](https://jkylearmstrong.github.io/TempleCBE/reference/fit_minipatch_ensemble.md)
and
[`loco_importance()`](https://jkylearmstrong.github.io/TempleCBE/reference/loco_importance.md)
(with Bonferroni-adjusted 90% intervals and the variance barrier
$`c_0 = 0.005`$) against **LOCO-Split** (a 75/25 train/test split with
ridge refits without each feature) across five synthetic scenarios
($`M = 50`$, $`\beta = (3, 2.5, 2, 1.5, 1)`$ on $`x_1, \dots, x_5`$):

1.  **Linear regression** ($`N = 500`$, plus Monte Carlo coverage of
    $`\Delta_j`$ on 5,000 fresh test points for signal $`x_3`$ and null
    $`x_6`$).
2.  **Nonlinear regression** ($`N = 500`$,
    $`f(x) = 3 \cdot \mathbf{1}_{[-2,2]}(x_1) x_1 + 2.5 \max(0, x_2) + 2 \min(0, x_3) + 1.5 \max(0, x_4) + \operatorname{sign}(x_5)`$).
3.  **Linear classification** ($`N = 500`$, Bernoulli with logit
    $`f(x)`$).
4.  **Nonlinear classification** ($`N = 500`$).
5.  **Correlated pair** (linear regression, $`N = 200`$,
    $`\operatorname{corr}(x_1, x_2) = 0.9`$).

Because running 25–50 replicates at $`K = 1000\text{--}2000`$ takes
several minutes, the table below loads the pre-computed output from
`inst/scripts/replicate_minipatch_loco.R` (`LOCO_REPS=25`,
`LOCO_K=1000`, stored in `inst/extdata/minipatch_loco_replication.csv`).
You can re-run the full study anytime from the package root:

``` bash
LOCO_REPS=50 LOCO_K=2000 Rscript inst/scripts/replicate_minipatch_loco.R
```

``` r

rep_path <- system.file("extdata", "minipatch_loco_replication.csv", package = "TempleCBE")
if (!nzchar(rep_path)) {
  rep_path <- file.path("..", "inst", "extdata", "minipatch_loco_replication.csv")
}
rep_df <- utils::read.csv(rep_path)
rep_df$scenario <- ifelse(
  rep_df$rho > 0,
  sprintf("%s %s (N=%d, rho=%.1f)", rep_df$design, rep_df$task, rep_df$n, rep_df$rho),
  sprintf("%s %s (N=%d)", rep_df$design, rep_df$task, rep_df$n)
)

summary_tbl <- data.frame(
  Scenario = rep_df$scenario,
  `LOCO-MP Power (x5)` = round(rep_df$power_x5, 2),
  `LOCO-Split Power (x5)` = round(rep_df$split_power_x5, 2),
  `LOCO-MP FP (x6)` = round(rep_df$fp_x6, 2),
  `LOCO-MP Width (x5)` = round(rep_df$width_x5, 3),
  `LOCO-Split Width (x5)` = round(rep_df$split_width_x5, 3),
  `Both Corr (x1,x2)` = round(rep_df$both_corr, 2),
  check.names = FALSE
)
knitr::kable(summary_tbl)
```

| Scenario | LOCO-MP Power (x5) | LOCO-Split Power (x5) | LOCO-MP FP (x6) | LOCO-MP Width (x5) | LOCO-Split Width (x5) | Both Corr (x1,x2) |
|:---|---:|---:|---:|---:|---:|---:|
| linear regression (N=500) | 0.68 | 0.96 | 0.08 | 0.075 | 0.251 | 1.0 |
| nonlinear regression (N=500) | 0.88 | 0.20 | 0.04 | 0.060 | 0.239 | 1.0 |
| linear classification (N=500) | 0.24 | 0.04 | 0.00 | 0.006 | 0.045 | 1.0 |
| nonlinear classification (N=500) | 0.40 | 0.04 | 0.00 | 0.006 | 0.032 | 0.8 |
| linear regression (N=200, rho=0.9) | 0.32 | 0.44 | 0.04 | 0.121 | 0.446 | 1.0 |

``` r

width_df <- rbind(
  data.frame(scenario = rep_df$scenario, method = "LOCO-MP", width = rep_df$width_x5),
  data.frame(scenario = rep_df$scenario, method = "LOCO-Split", width = rep_df$split_width_x5)
)
width_df$scenario <- factor(width_df$scenario, levels = rev(rep_df$scenario))

ggplot(width_df, aes(x = width, y = scenario, fill = method)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.6) +
  labs(x = "Mean 90% CI width for x5", y = NULL, fill = NULL) +
  theme_minimal()
```

![](minipatch_loco_files/figure-html/fig-width-comparison-1.png)

Figure 2: 90% confidence interval width for the weakest signal feature
(x5): LOCO-MP versus LOCO-Split across all five scenarios.

The empirical results match the paper’s headline findings:

- **Substantially narrower intervals** than LOCO-Split across every
  scenario (roughly $`3\times\text{--}7\times`$ narrower for $`x_5`$).
- **Higher detection power** in the nonlinear regression (`0.88` vs
  `0.20`) and both classification settings (`0.24`/`0.40` vs `0.04`),
  while keeping null false positives (`x6`) low (`0.00`–`0.08`).
- **Correlated signals detected together:** Under
  $`\operatorname{corr}(x_1, x_2) = 0.9`$ ($`N = 200`$), LOCO-MP detects
  both correlated features in `100%` of replicates.
- **Monte Carlo target coverage** (linear regression, $`N = 500`$): 0.88
  for signal $`x_3`$ and 0.8 for null $`x_6`$ (nominal `0.90`).
