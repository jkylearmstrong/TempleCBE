#!/usr/bin/env Rscript
# Replication of the synthetic studies in Gan, Zheng & Allen (arXiv:2206.02088),
# Section 4.1, using TempleCBE's fit_minipatch_ensemble() / loco_importance().
#
# Paper design: M = 50 standard-normal features; linear f(x) = x'beta with
# beta = (3, 2.5, 2, 1.5, 1) on the first five features, or nonlinear
# f(x) = 3*1[-2,2](x1)*x1 + 2.5*max(0,x2) + 2*min(0,x3) + 1.5*max(0,x4)
#        + sign(x5);
# regression y = f(x) + N(0,1), classification y ~ Bernoulli(plogis(f(x))).
# Minipatches m = 0.5*M, n = N^0.8, K = 10,000 in the paper; 90% intervals
# with the variance barrier (c0 = 0.005). The paper uses 100 replicates and
# N from 100 to 2000, with ridge, decision-tree, and kernel base learners.
#
# This lean replication uses the ridge learner, K = 2000 patches (env
# LOCO_K), 50 replicates (env LOCO_REPS), and reports, per scenario:
#   * power: fraction of replicates where the weakest signal feature (x5,
#     beta = 1) has its 90% interval above 0 (Bonferroni over 50 features,
#     as in the paper's Figure 2);
#   * false positives: fraction where a null feature (x6) is above 0;
#   * mean interval width for x5 and x6;
#   * the same power/width for LOCO-Split (75/25 split, ridge refit without
#     each feature), the paper's main comparator;
#   * coverage of the (Monte Carlo approximated) target Delta_j for a signal
#     (x3) and null (x6) feature in linear regression, where the target is
#     approximated on 5,000 fresh test points as the error of the
#     sub-ensemble of patches not using j minus the full ensemble's error;
#   * the correlated-pair setting (corr(x1, x2) = 0.9, N = 200): how often
#     both correlated signals are detected, LOCO-MP versus LOCO-Split.
#
# Not replicated: tree/kernel base learners, the full N sweep for every
# scenario, and the ROSMAP Alzheimer's case study (data not public here).
#
# Run from the package root after pkgload::load_all(), or with TempleCBE
# installed:  Rscript inst/scripts/replicate_minipatch_loco.R

if (!exists("fit_minipatch_ensemble")) {
  if (requireNamespace("pkgload", quietly = TRUE) && file.exists("DESCRIPTION")) {
    pkgload::load_all(".", quiet = TRUE)
  } else {
    library(TempleCBE)
  }
}

reps <- as.integer(Sys.getenv("LOCO_REPS", "50"))
K <- as.integer(Sys.getenv("LOCO_K", "2000"))
M <- 50L
beta <- c(3, 2.5, 2, 1.5, 1)

simulate <- function(n, design = c("linear", "nonlinear"),
                     task = c("regression", "classification"), rho = 0) {
  design <- match.arg(design)
  task <- match.arg(task)
  x <- matrix(rnorm(n * M), n, M)
  if (rho != 0) x[, 2] <- rho * x[, 1] + sqrt(1 - rho^2) * x[, 2]
  colnames(x) <- paste0("x", seq_len(M))
  f <- if (design == "linear") {
    as.vector(x[, 1:5] %*% beta)
  } else {
    3 * (abs(x[, 1]) <= 2) * x[, 1] + 2.5 * pmax(0, x[, 2]) +
      2 * pmin(0, x[, 3]) + 1.5 * pmax(0, x[, 4]) + sign(x[, 5])
  }
  y <- if (task == "regression") f + rnorm(n) else rbinom(n, 1, plogis(f))
  list(x = x, y = y)
}

# LOCO-Split comparator: 75/25 split, ridge refit without each feature,
# normal interval on the test-set error differences.
loco_split <- function(x, y, task, features = c(5, 6)) {
  n <- nrow(x)
  train <- sample.int(n, floor(0.75 * n))
  test <- setdiff(seq_len(n), train)
  fit_pred <- function(cols) {
    fit <- TempleCBE:::.mp_fit_ridge(x[train, cols, drop = FALSE],
                                     TempleCBE:::.mp_y_numeric(y[train], task),
                                     task, 0.1)
    eta <- as.vector(fit$intercept + x[test, cols, drop = FALSE] %*% fit$coef)
    if (task == "classification") plogis(eta) else eta
  }
  err <- function(pred) TempleCBE:::.mp_error(
    TempleCBE:::.mp_y_numeric(y[test], task), pred, task)
  err_full <- err(fit_pred(seq_len(ncol(x))))
  vapply(features, function(j) {
    delta <- err(fit_pred(setdiff(seq_len(ncol(x)), j))) - err_full
    c(estimate = mean(delta), width = 2 * qnorm(0.95) * sd(delta) / sqrt(length(delta)),
      lower = mean(delta) - qnorm(1 - 0.1 / (2 * M)) * sd(delta) / sqrt(length(delta)))
  }, numeric(3))
}

run_scenario <- function(design, task, n, rho = 0, coverage = FALSE) {
  out <- replicate(reps, {
    dat <- simulate(n, design, task, rho)
    ens <- fit_minipatch_ensemble(dat$x, dat$y, task = task, K = K, seed = sample.int(1e6, 1))
    res <- loco_importance(ens, conf_level = 0.9, p_adjust = "bonferroni",
                           seed = sample.int(1e6, 1))
    z_bonf <- qnorm(1 - 0.1 / (2 * M))
    lower_bonf <- res$importance - z_bonf * res$std_error
    names(lower_bonf) <- res$term
    split <- loco_split(dat$x, dat$y, task)
    cover <- c(NA, NA)
    if (coverage) {
      test <- simulate(5000, design, task, rho)
      full_pred <- predict(ens, test$x)
      for (i in 1:2) {
        j <- c(3, 6)[i]
        # Target approximated on fresh test points: error of the sub-ensemble
        # of patches not using j, minus error of the full ensemble.
        cols <- which(!ens$has_feat[j, ])
        sub <- ens
        sub$K <- length(cols)
        sub$models <- ens$models[cols]
        sub$feat_idx <- ens$feat_idx[cols]
        target <- mean(abs(test$y - predict(sub, test$x))) -
          mean(abs(test$y - full_pred))
        row <- res[res$term == paste0("x", j), ]
        cover[i] <- row$conf_low <= target && target <= row$conf_high
      }
    }
    c(
      power_x5 = unname(lower_bonf["x5"] > 0),
      fp_x6 = unname(lower_bonf["x6"] > 0),
      both_corr = unname(lower_bonf["x1"] > 0 && lower_bonf["x2"] > 0),
      width_x5 = with(res[res$term == "x5", ], conf_high - conf_low),
      width_x6 = with(res[res$term == "x6", ], conf_high - conf_low),
      split_power_x5 = unname(split["lower", 1] > 0),
      split_width_x5 = unname(split["width", 1]),
      cover_x3 = cover[1], cover_x6 = cover[2]
    )
  })
  rowMeans(out, na.rm = TRUE)
}

set.seed(20261214)
cat(sprintf("LOCO-MP replication: %d replicates, K = %d patches, M = %d, 90%% intervals\n\n",
            reps, K, M))
scenarios <- list(
  list("linear", "regression", 500, 0, TRUE),
  list("nonlinear", "regression", 500, 0, FALSE),
  list("linear", "classification", 500, 0, FALSE),
  list("nonlinear", "classification", 500, 0, FALSE),
  list("linear", "regression", 200, 0.9, FALSE)
)
for (s in scenarios) {
  label <- sprintf("%s %s, N = %d%s", s[[1]], s[[2]], s[[3]],
                   if (s[[4]] != 0) sprintf(", corr(x1,x2) = %.1f", s[[4]]) else "")
  r <- run_scenario(s[[1]], s[[2]], s[[3]], s[[4]], s[[5]])
  cat(label, "\n")
  cat(sprintf("  LOCO-MP power (x5) %.2f | false pos (x6) %.2f | width x5 %.3f, x6 %.3f\n",
              r["power_x5"], r["fp_x6"], r["width_x5"], r["width_x6"]))
  cat(sprintf("  LOCO-Split power (x5) %.2f | width x5 %.3f\n",
              r["split_power_x5"], r["split_width_x5"]))
  if (s[[4]] != 0) cat(sprintf("  both correlated signals detected: %.2f\n", r["both_corr"]))
  if (s[[5]]) cat(sprintf("  coverage of MC target: signal x3 %.2f, null x6 %.2f (nominal 0.90)\n",
                          r["cover_x3"], r["cover_x6"]))
}
cat("\nPaper's headline findings: valid coverage in all scenarios; narrower\n",
    "intervals than LOCO-Split; more signal features detected, including\n",
    "both members of a correlated pair where LOCO-Split misses the strongest.\n")
