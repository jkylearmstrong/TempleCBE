test_that("minipatch LOCO finds signal and leaves nulls near zero (regression)", {
  set.seed(42)
  n <- 300
  x <- matrix(rnorm(n * 10), n, 10)
  colnames(x) <- paste0("x", 1:10)
  y <- 3 * x[, 1] + 2 * x[, 2] + rnorm(n)
  ens <- fit_minipatch_ensemble(x, y, K = 800, seed = 1)
  expect_equal(ens$n_patch, floor(n^0.8))
  expect_equal(ens$m_patch, 5L)
  res <- loco_importance(ens, conf_level = 0.9, seed = 2)
  sig <- res[res$term %in% c("x1", "x2"), ]
  null <- res[!res$term %in% c("x1", "x2"), ]
  expect_true(all(sig$conf_low > 0))
  # Null importance is negative here, as in the paper: occluding a null
  # feature raises the signal density of the remaining patches.
  expect_true(all(null$importance < 0))
  expect_true(all(null$conf_high < min(sig$conf_low)))
  expect_true(all(res$conf_low <= res$importance & res$importance <= res$conf_high))
})

test_that("minipatch LOCO works for classification", {
  set.seed(7)
  n <- 400
  x <- matrix(rnorm(n * 8), n, 8)
  y <- rbinom(n, 1, plogis(2 * x[, 1]))
  ens <- fit_minipatch_ensemble(x, y, K = 600, seed = 3)
  expect_equal(ens$task, "classification")
  res <- loco_importance(ens, seed = 4)
  expect_equal(res$term[1], "x1")
  expect_true(res$conf_low[1] > 0)
})

test_that("seed makes minipatch subsampling deterministic and restores RNG", {
  set.seed(99)
  x <- matrix(rnorm(100 * 5), 100, 5)
  y <- x[, 1] + rnorm(100)
  a <- fit_minipatch_ensemble(x, y, K = 100, seed = 5)
  b <- fit_minipatch_ensemble(x, y, K = 100, seed = 5)
  expect_identical(a$pred, b$pred)
  set.seed(123)
  before <- .Random.seed
  invisible(fit_minipatch_ensemble(x, y, K = 50, seed = 5))
  expect_identical(.Random.seed, before)
})

test_that("custom learner and tree learner run through the same interface", {
  set.seed(11)
  x <- matrix(rnorm(150 * 6), 150, 6)
  y <- 2 * (x[, 1] > 0) + rnorm(150)
  ens <- fit_minipatch_ensemble(
    x, y, K = 200, seed = 6, learner = "custom",
    fit_fun = function(x, y) list(mu = mean(y), b = coef(lm(y ~ x - 1))),
    predict_fun = function(model, newx) as.vector(newx %*% model$b)
  )
  expect_true(all(is.finite(loco_importance(ens, barrier = FALSE)$importance)))
  skip_if_not_installed("rpart")
  ens_tree <- fit_minipatch_ensemble(x, y, K = 200, seed = 6, learner = "tree")
  res_tree <- loco_importance(ens_tree, seed = 7)
  expect_equal(res_tree$term[1], "x1")
})

test_that("tune_minipatch_size picks by LOO error and returns a usable ensemble", {
  set.seed(21)
  x <- matrix(rnorm(200 * 10), 200, 10)
  y <- x[, 1] + rnorm(200)
  tuned <- tune_minipatch_size(x, y, K = 300, seed = 8)
  expect_equal(nrow(tuned$results), 2L)
  expect_equal(unname(tuned$best["n_patch"]),
               tuned$results$n_patch[which.min(tuned$results$loo_error)])
  expect_s3_class(tuned$ensemble, "minipatch_ensemble")
  expect_true(all(is.finite(predict(tuned$ensemble, x[1:5, ]))))
})

test_that("input validation is explicit", {
  expect_error(fit_minipatch_ensemble(matrix(rnorm(50), 50, 1), rnorm(50)),
               "at least 2 predictors")
  expect_error(
    fit_minipatch_ensemble(matrix(rnorm(200), 50, 4), rnorm(50), n_patch = 50),
    "n_patch"
  )
  x <- matrix(rnorm(200), 50, 4)
  x[1, 1] <- NA
  expect_error(fit_minipatch_ensemble(x, rnorm(50)), "complete and finite")
})
