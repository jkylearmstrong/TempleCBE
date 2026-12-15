#' Minipatch Ensembles and LOCO Feature Importance Inference
#'
#' Implements the LOCO-MP framework of Gan, Zheng, and Allen (arXiv:2206.02088)
#' for regression and classification: an ensemble of base models, each trained
#' on a random subsample of both observations (a "minipatch" of size
#' `n_patch`) and features (size `m_patch`), gives leave-one-observation-out
#' (LOO) and leave-one-covariate-out (LOCO) predictions by averaging over the
#' patches that exclude the observation (and, for LOCO, the feature). The
#' per-observation increase in prediction error when feature `j` is occluded
#' estimates its LOCO importance, with a normal confidence interval from the
#' sample variance of those increases -- no data splitting and no refitting.
#' For penalized Cox models see [loco_mp_coxnet()], which uses a related
#' out-of-bag contrast with IPCW Brier loss.
#'
#' @details
#' Defaults follow the paper's simulations: `n_patch = floor(N^0.8)`,
#' `m_patch = floor(M/2)`, and a large `K` (the paper uses 10,000 patches;
#' the default here is 2,000, which is usually plenty for the ridge learner).
#' The error function is absolute error for regression and
#' `1 - predicted probability of the observed class` for classification, as
#' in the paper.
#'
#' **Vanishing variance.** For a null feature the per-observation error
#' increases can have near-zero variance, making the plain interval
#' anti-conservative. With `barrier = TRUE` (default), `loco_importance()`
#' widens the interval using the paper's variance barrier: the standard
#' error is floored at `barrier_c * sqrt(n_patch * stability * log(N) / N)`,
#' where `stability` estimates the base learner's stability `stb(m, n)` by
#' the paper's Algorithm 2 (refit `stability_pairs` patches with one
#' observation swapped and average the squared prediction differences
#' out of patch), and `barrier_c = 0.005` as in the paper.
#'
#' Note the target for a null feature is typically slightly negative, not
#' zero: patches without it have a higher signal density (the paper's
#' Theorem 1), so significance is read from the interval lying above 0.
#'
#' **Tuning.** [tune_minipatch_size()] selects `(m_patch, n_patch)` by
#' leave-one-out prediction error over a candidate grid (the paper's
#' Algorithm 3); the paper shows the interval remains asymptotically valid
#' after this data-driven selection.
#'
#' @param x Numeric matrix or data frame of predictors (complete, finite).
#' @param y Response: numeric for regression; binary `0`/`1`, logical, or a
#'   two-level factor for classification.
#' @param task `"regression"` or `"classification"`. Inferred from `y` when
#'   `NULL` (factor/logical/two-valued 0-1 responses are classification).
#' @param learner Base learner trained on each minipatch: `"ridge"`
#'   (ridge regression, or ridge-penalized logistic regression for
#'   classification, fitted in closed form / by IRLS), `"tree"`
#'   ([rpart::rpart()], if installed), or `"custom"` with `fit_fun` and
#'   `predict_fun`.
#' @param fit_fun,predict_fun For `learner = "custom"`: `fit_fun(x, y)` is
#'   called with the minipatch predictor matrix and response and returns a
#'   model; `predict_fun(model, newx)` returns numeric predictions (for
#'   classification, the predicted probability of class 1).
#' @param K Number of minipatches.
#' @param n_patch,m_patch Minipatch sizes: observations and features per
#'   patch. Default `floor(N^0.8)` and `floor(M/2)`.
#' @param lambda Ridge penalty for `learner = "ridge"` (intercept
#'   unpenalized; predictors are not standardized, matching the paper's
#'   fixed small penalty on standardized-scale simulations).
#' @param seed Optional seed for the subsampling; the caller's RNG state is
#'   restored on exit.
#' @return `fit_minipatch_ensemble()` returns an object of class
#'   `"minipatch_ensemble"` with the patch memberships, the `N x K` matrix
#'   of each patch model's predictions on the training data, LOO predictions,
#'   and everything [loco_importance()] needs. `predict()` averages all
#'   patch models on new data.
#' @references Gan, L., Zheng, L., and Allen, G. I. (2022). LOCO Feature
#'   Importance Inference without Data Splitting via Minipatch Ensembles.
#'   arXiv:2206.02088.
#' @seealso [loco_importance()], [tune_minipatch_size()], [loco_mp_coxnet()]
#' @export
#' @examples
#' set.seed(1)
#' x <- matrix(rnorm(200 * 6), 200, 6)
#' y <- 2 * x[, 1] + rnorm(200)
#' ens <- fit_minipatch_ensemble(x, y, K = 500, seed = 1)
#' loco_importance(ens)
fit_minipatch_ensemble <- function(x, y, task = NULL,
                                   learner = c("ridge", "tree", "custom"),
                                   fit_fun = NULL, predict_fun = NULL,
                                   K = 2000, n_patch = NULL, m_patch = NULL,
                                   lambda = 0.1, seed = NULL) {
  learner <- match.arg(learner)
  x <- .mp_check_x(x)
  n <- nrow(x)
  m <- ncol(x)
  if (m < 2L) stop("LOCO importance needs at least 2 predictors; got ", m, ".", call. = FALSE)
  if (n < 10L) stop("Minipatch ensembles need at least 10 observations; got ", n, ".", call. = FALSE)
  task <- .mp_task(y, task)
  y_num <- .mp_y_numeric(y, task)
  if (length(y_num) != n) stop("`y` must have one value per row of `x`.", call. = FALSE)
  if (learner == "custom" && (is.null(fit_fun) || is.null(predict_fun))) {
    stop("`learner = \"custom\"` needs both `fit_fun` and `predict_fun`.", call. = FALSE)
  }
  if (learner == "tree") rlang::check_installed("rpart", reason = "for learner = \"tree\".")
  K <- as.integer(K)
  if (is.na(K) || K < 10L) stop("`K` must be at least 10.", call. = FALSE)
  n_patch <- .mp_patch_size(n_patch, floor(n^0.8), n, "n_patch")
  m_patch <- .mp_patch_size(m_patch, floor(m / 2), m, "m_patch")

  if (!is.null(seed)) {
    old_seed <- .mp_local_seed(seed)
    on.exit(.mp_restore_seed(old_seed), add = TRUE)
  }
  obs_idx <- replicate(K, sort(sample.int(n, n_patch)), simplify = FALSE)
  feat_idx <- replicate(K, sort(sample.int(m, m_patch)), simplify = FALSE)

  models <- vector("list", K)
  pred <- matrix(NA_real_, n, K)
  for (k in seq_len(K)) {
    fit <- .mp_fit(x[obs_idx[[k]], feat_idx[[k]], drop = FALSE], y_num[obs_idx[[k]]],
                   task, learner, fit_fun, lambda)
    models[[k]] <- fit
    pred[, k] <- .mp_predict(fit, x[, feat_idx[[k]], drop = FALSE],
                             task, learner, predict_fun)
  }
  if (any(!is.finite(pred))) {
    stop("Some minipatch predictions were not finite; check the base learner.", call. = FALSE)
  }
  in_bag <- matrix(FALSE, n, K)
  for (k in seq_len(K)) in_bag[obs_idx[[k]], k] <- TRUE
  has_feat <- matrix(FALSE, m, K)
  for (k in seq_len(K)) has_feat[feat_idx[[k]], k] <- TRUE

  loo <- .mp_loo_pred(pred, in_bag)
  structure(
    list(
      x = x, y = y_num, task = task, learner = learner,
      fit_fun = fit_fun, predict_fun = predict_fun, lambda = lambda,
      K = K, n_patch = n_patch, m_patch = m_patch,
      obs_idx = obs_idx, feat_idx = feat_idx, models = models,
      pred = pred, in_bag = in_bag, has_feat = has_feat,
      loo_pred = loo, loo_error = mean(.mp_error(y_num, loo, task)),
      feature_names = colnames(x)
    ),
    class = "minipatch_ensemble"
  )
}

#' @rdname fit_minipatch_ensemble
#' @param object A `minipatch_ensemble` object.
#' @param newdata Numeric matrix or data frame with the training predictors.
#' @param ... Not used.
#' @export
predict.minipatch_ensemble <- function(object, newdata, ...) {
  newx <- .mp_check_x(newdata)
  if (ncol(newx) != ncol(object$x)) {
    stop("`newdata` must have ", ncol(object$x), " predictors.", call. = FALSE)
  }
  if (object$learner == "ridge" && object$task == "regression") {
    # The ensemble average of linear predictors is the linear predictor of
    # the averaged coefficients (zero for features a patch did not use).
    coef <- numeric(ncol(object$x))
    intercept <- 0
    for (k in seq_len(object$K)) {
      coef[object$feat_idx[[k]]] <- coef[object$feat_idx[[k]]] + object$models[[k]]$coef
      intercept <- intercept + object$models[[k]]$intercept
    }
    eta <- as.vector(intercept / object$K + newx %*% (coef / object$K))
    return(eta)
  }
  preds <- vapply(seq_len(object$K), function(k) {
    .mp_predict(object$models[[k]], newx[, object$feat_idx[[k]], drop = FALSE],
                object$task, object$learner, object$predict_fun)
  }, numeric(nrow(newx)))
  rowMeans(preds)
}

#' @export
print.minipatch_ensemble <- function(x, ...) {
  cat("<minipatch_ensemble> ", x$task, ", learner = ", x$learner, "\n", sep = "")
  cat("  N =", nrow(x$x), " M =", ncol(x$x), " K =", x$K,
      " n_patch =", x$n_patch, " m_patch =", x$m_patch, "\n")
  cat("  Leave-one-out error:", format(x$loo_error, digits = 4), "\n")
  invisible(x)
}

#' LOCO Feature Importance Inference from a Minipatch Ensemble
#'
#' Computes, for every feature, the LOCO importance estimate and confidence
#' interval of Gan, Zheng, and Allen (arXiv:2206.02088, Algorithm 1) from a
#' fitted [fit_minipatch_ensemble()]: the mean per-observation error increase
#' when the feature is occluded (LOO + LOCO ensemble prediction versus LOO
#' ensemble prediction), with a normal interval from the sample variance,
#' optionally widened by the paper's variance barrier for null features.
#'
#' @param object A `minipatch_ensemble` object.
#' @param conf_level Confidence level for the two-sided intervals.
#' @param barrier Logical; apply the variance barrier (see
#'   [fit_minipatch_ensemble()]).
#' @param barrier_c Barrier constant; `0.005` in the paper.
#' @param stability_pairs Number of swapped-observation patch pairs used to
#'   estimate base-learner stability for the barrier (20 in the paper).
#' @param p_adjust Multiple-testing adjustment for the two-sided p-values
#'   (the paper uses Bonferroni in its figures).
#' @param seed Optional seed for the stability estimation.
#' @return A tibble with one row per feature: `term`, `importance`,
#'   `std_error` (after the barrier floor, if applied), `statistic`,
#'   `p_value`, `p_adjusted`, `conf_low`, `conf_high`, and `barrier_applied`.
#' @references Gan, L., Zheng, L., and Allen, G. I. (2022). LOCO Feature
#'   Importance Inference without Data Splitting via Minipatch Ensembles.
#'   arXiv:2206.02088.
#' @seealso [fit_minipatch_ensemble()], [tune_minipatch_size()]
#' @export
#' @examples
#' set.seed(1)
#' x <- matrix(rnorm(200 * 6), 200, 6)
#' y <- 2 * x[, 1] + rnorm(200)
#' ens <- fit_minipatch_ensemble(x, y, K = 500, seed = 1)
#' loco_importance(ens, conf_level = 0.9)
loco_importance <- function(object, conf_level = 0.9, barrier = TRUE,
                            barrier_c = 0.005, stability_pairs = 20,
                            p_adjust = c("none", "bonferroni", "holm", "BH", "fdr"),
                            seed = NULL) {
  if (!inherits(object, "minipatch_ensemble")) {
    stop("`object` must be a `minipatch_ensemble` from fit_minipatch_ensemble().", call. = FALSE)
  }
  p_adjust <- match.arg(p_adjust)
  if (conf_level <= 0 || conf_level >= 1) stop("`conf_level` must be in (0, 1).", call. = FALSE)
  n <- nrow(object$x)
  m <- ncol(object$x)
  err_loo <- .mp_error(object$y, object$loo_pred, object$task)

  floor_se <- 0
  if (isTRUE(barrier)) {
    stability <- .mp_stability(object, stability_pairs, seed)
    floor_se <- barrier_c * sqrt(object$n_patch * stability * log(n) / n)
  }
  z_crit <- stats::qnorm(1 - (1 - conf_level) / 2)

  rows <- vector("list", m)
  for (j in seq_len(m)) {
    cols <- which(!object$has_feat[j, ])
    loco_pred <- .mp_loo_pred(object$pred[, cols, drop = FALSE],
                              object$in_bag[, cols, drop = FALSE])
    delta <- .mp_error(object$y, loco_pred, object$task) - err_loo
    estimate <- mean(delta)
    se <- stats::sd(delta) / sqrt(n)
    se_used <- max(se, floor_se)
    statistic <- if (se_used > 0) estimate / se_used else 0
    rows[[j]] <- tibble::tibble(
      term = object$feature_names[j],
      importance = estimate,
      std_error = se_used,
      statistic = statistic,
      p_value = 2 * stats::pnorm(-abs(statistic)),
      conf_low = estimate - z_crit * se_used,
      conf_high = estimate + z_crit * se_used,
      barrier_applied = floor_se > se
    )
  }
  out <- purrr::list_rbind(rows)
  out$p_adjusted <- stats::p.adjust(out$p_value, method = p_adjust)
  out <- out[, c("term", "importance", "std_error", "statistic", "p_value",
                 "p_adjusted", "conf_low", "conf_high", "barrier_applied")]
  out[order(-out$importance), ]
}

#' Tune Minipatch Sizes by Leave-One-Out Error
#'
#' The paper's Algorithm 3: fit a minipatch ensemble at each candidate
#' `(m_patch, n_patch)` size, score it by leave-one-observation-out
#' prediction error, and keep the best. The paper shows LOCO intervals from
#' the selected ensemble remain asymptotically valid.
#'
#' @param x,y,task,learner,fit_fun,predict_fun,lambda,seed As in
#'   [fit_minipatch_ensemble()].
#' @param candidates A data frame with columns `m_patch` and `n_patch`, or a
#'   list of length-2 numeric vectors `c(m_patch, n_patch)`. Default: the
#'   paper's two regimes, `(floor(sqrt(M)), floor(sqrt(N)))` and
#'   `(floor(M/2), floor(N^0.8))`.
#' @param K Number of minipatches per candidate ensemble.
#' @return A list with `best` (the selected sizes), `results` (a tibble of
#'   candidate sizes and LOO errors), and `ensemble` (the fitted
#'   `minipatch_ensemble` at the selected size, ready for
#'   [loco_importance()]).
#' @export
tune_minipatch_size <- function(x, y, candidates = NULL, K = 2000, task = NULL,
                                learner = c("ridge", "tree", "custom"),
                                fit_fun = NULL, predict_fun = NULL,
                                lambda = 0.1, seed = NULL) {
  learner <- match.arg(learner)
  x_mat <- .mp_check_x(x)
  n <- nrow(x_mat)
  m <- ncol(x_mat)
  if (is.null(candidates)) {
    candidates <- data.frame(
      m_patch = c(max(1L, floor(sqrt(m))), max(1L, floor(m / 2))),
      n_patch = c(max(5L, floor(sqrt(n))), max(5L, floor(n^0.8)))
    )
    candidates <- unique(candidates)
  }
  if (is.list(candidates) && !is.data.frame(candidates)) {
    candidates <- data.frame(
      m_patch = vapply(candidates, function(z) z[1], numeric(1)),
      n_patch = vapply(candidates, function(z) z[2], numeric(1))
    )
  }
  fits <- vector("list", nrow(candidates))
  errors <- numeric(nrow(candidates))
  for (i in seq_len(nrow(candidates))) {
    fits[[i]] <- fit_minipatch_ensemble(
      x_mat, y, task = task, learner = learner, fit_fun = fit_fun,
      predict_fun = predict_fun, K = K,
      n_patch = candidates$n_patch[i], m_patch = candidates$m_patch[i],
      lambda = lambda, seed = if (is.null(seed)) NULL else seed + i - 1L
    )
    errors[i] <- fits[[i]]$loo_error
  }
  best <- which.min(errors)
  list(
    best = c(m_patch = candidates$m_patch[best], n_patch = candidates$n_patch[best]),
    results = tibble::tibble(
      m_patch = candidates$m_patch, n_patch = candidates$n_patch, loo_error = errors
    ),
    ensemble = fits[[best]]
  )
}

# --- internals ---------------------------------------------------------------

.mp_check_x <- function(x) {
  x <- as.matrix(x)
  if (!is.numeric(x)) stop("`x` must be numeric.", call. = FALSE)
  if (any(!is.finite(x))) stop("`x` must be complete and finite.", call. = FALSE)
  if (is.null(colnames(x))) colnames(x) <- paste0("x", seq_len(ncol(x)))
  x
}

.mp_task <- function(y, task) {
  if (!is.null(task)) return(match.arg(task, c("regression", "classification")))
  if (is.factor(y) || is.logical(y)) return("classification")
  if (is.numeric(y) && all(y %in% c(0, 1)) && length(unique(y)) == 2L) {
    return("classification")
  }
  "regression"
}

.mp_y_numeric <- function(y, task) {
  if (task == "classification") {
    if (is.factor(y)) {
      if (nlevels(y) != 2L) stop("Classification `y` must have exactly 2 levels.", call. = FALSE)
      return(as.numeric(y) - 1)
    }
    y <- as.numeric(y)
    if (!all(y %in% c(0, 1))) stop("Classification `y` must be coded 0/1.", call. = FALSE)
    return(y)
  }
  y <- as.numeric(y)
  if (any(!is.finite(y))) stop("`y` must be complete and finite.", call. = FALSE)
  y
}

.mp_patch_size <- function(size, default, total, name) {
  if (is.null(size)) size <- default
  size <- as.integer(size)
  if (is.na(size) || size < 1L || size >= total) {
    stop("`", name, "` must be between 1 and ", total - 1L, "; got ", size, ".", call. = FALSE)
  }
  size
}

.mp_error <- function(y, pred, task) {
  if (task == "classification") {
    p <- pmin(pmax(pred, 0), 1)
    ifelse(y == 1, 1 - p, p)
  } else {
    abs(y - pred)
  }
}

# LOO ensemble prediction: average patch predictions over patches that did
# not train on observation i.
.mp_loo_pred <- function(pred, in_bag) {
  count <- rowSums(!in_bag)
  if (any(count == 0)) {
    stop("Some observations are in every minipatch; increase K or reduce n_patch.",
         call. = FALSE)
  }
  (rowSums(pred) - rowSums(pred * in_bag)) / count
}

.mp_fit <- function(x, y, task, learner, fit_fun, lambda) {
  switch(learner,
    ridge = .mp_fit_ridge(x, y, task, lambda),
    tree = {
      df <- data.frame(y = if (task == "classification") factor(y) else y, x,
                       check.names = FALSE)
      rpart::rpart(y ~ ., data = df,
                   method = if (task == "classification") "class" else "anova")
    },
    custom = fit_fun(x, y)
  )
}

.mp_predict <- function(fit, newx, task, learner, predict_fun) {
  switch(learner,
    ridge = {
      eta <- as.vector(fit$intercept + newx %*% fit$coef)
      if (task == "classification") stats::plogis(eta) else eta
    },
    tree = {
      df <- data.frame(newx, check.names = FALSE)
      if (task == "classification") {
        stats::predict(fit, newdata = df, type = "prob")[, "1"]
      } else {
        as.vector(stats::predict(fit, newdata = df))
      }
    },
    custom = as.numeric(predict_fun(fit, newx))
  )
}

.mp_fit_ridge <- function(x, y, task, lambda) {
  # Center so the intercept is unpenalized.
  x_mean <- colMeans(x)
  xc <- sweep(x, 2, x_mean)
  if (task == "regression") {
    y_mean <- mean(y)
    coef <- as.vector(solve(crossprod(xc) + lambda * diag(ncol(x)),
                            crossprod(xc, y - y_mean)))
    return(list(intercept = y_mean - sum(x_mean * coef), coef = coef))
  }
  # Ridge-penalized logistic regression by IRLS.
  beta <- rep(0, ncol(x))
  intercept <- stats::qlogis(mean(y))
  for (iter in seq_len(50)) {
    eta <- as.vector(intercept + xc %*% beta)
    p <- stats::plogis(eta)
    w <- pmax(p * (1 - p), 1e-9)
    grad <- c(sum(y - p), as.vector(crossprod(xc, y - p)) - lambda * beta)
    hess <- rbind(
      c(sum(w), as.vector(crossprod(xc, w))),
      cbind(as.vector(crossprod(xc, w)), crossprod(xc * w, xc) + lambda * diag(ncol(x)))
    )
    step <- as.vector(solve(hess, grad))
    intercept <- intercept + step[1]
    beta <- beta + step[-1]
    if (max(abs(step)) < 1e-8) break
  }
  list(intercept = intercept - sum(x_mean * beta), coef = beta)
}

# Paper Algorithm 2: swap one observation in each of `pairs` trained
# minipatches, refit, and average squared prediction differences over
# observations out of both patches.
.mp_stability <- function(object, pairs, seed) {
  n <- nrow(object$x)
  if (!is.null(seed)) {
    old_seed <- .mp_local_seed(seed)
    on.exit(.mp_restore_seed(old_seed), add = TRUE)
  }
  chosen <- sample.int(object$K, min(pairs, object$K))
  deltas <- numeric(length(chosen))
  for (i in seq_along(chosen)) {
    k <- chosen[i]
    idx <- object$obs_idx[[k]]
    feat <- object$feat_idx[[k]]
    out <- setdiff(seq_len(n), idx)
    swapped <- sort(c(setdiff(idx, sample(idx, 1)), sample(out, 1)))
    fit <- .mp_fit(object$x[swapped, feat, drop = FALSE], object$y[swapped],
                   object$task, object$learner, object$fit_fun, object$lambda)
    eval_idx <- setdiff(out, swapped)
    if (length(eval_idx) == 0L) eval_idx <- out
    new_pred <- .mp_predict(fit, object$x[eval_idx, feat, drop = FALSE],
                            object$task, object$learner, object$predict_fun)
    deltas[i] <- mean((object$pred[eval_idx, k] - new_pred)^2)
  }
  mean(deltas)
}

.mp_local_seed <- function(seed) {
  old <- if (exists(".Random.seed", envir = .GlobalEnv)) {
    get(".Random.seed", envir = .GlobalEnv)
  }
  set.seed(seed)
  old
}

.mp_restore_seed <- function(old) {
  if (is.null(old)) {
    if (exists(".Random.seed", envir = .GlobalEnv)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  } else {
    assign(".Random.seed", old, envir = .GlobalEnv)
  }
}
