# checkpoint_map() fingerprint: captured values, package calls, safe keys,
# and schema-version discipline (B1, residual of R7-03).

ckpt_fp <- function(res) attr(res, "checkpoint_run_fingerprint")

test_that("a changed captured global recomputes instead of reusing the old result", {
  dir <- withr::local_tempdir()
  env <- new.env(parent = globalenv())
  assign("k", 2, envir = env)
  f <- local(function(x) x * k, envir = env)

  r1 <- checkpoint_map(1:3, f, checkpoint_dir = dir)
  expect_equal(unname(unlist(r1)), c(2, 4, 6))

  assign("k", 3, envir = env)
  r2 <- suppressMessages(checkpoint_map(1:3, f, checkpoint_dir = dir))
  expect_equal(unname(unlist(r2)), c(3, 6, 9))
  expect_false(identical(ckpt_fp(r1), ckpt_fp(r2)))
})

test_that("a value captured by a function factory is part of the fingerprint", {
  dir <- withr::local_tempdir()
  make <- function(k) function(x) x + k
  r1 <- checkpoint_map(1:2, make(10), checkpoint_dir = dir)
  r2 <- suppressMessages(checkpoint_map(1:2, make(20), checkpoint_dir = dir))
  expect_equal(unname(unlist(r2)), c(21, 22))
  expect_false(identical(ckpt_fp(r1), ckpt_fp(r2)))
})

test_that("a captured helper function's body and its own captured values are followed", {
  dir <- withr::local_tempdir()
  env <- new.env(parent = globalenv())
  local({
    offset <- 1
    helper <- function(x) x + offset
    f <- function(x) helper(x) * 2
  }, envir = env)

  r1 <- checkpoint_map(1:2, env$f, checkpoint_dir = dir)
  expect_equal(unname(unlist(r1)), c(4, 6))

  assign("offset", 5, envir = env)
  r2 <- suppressMessages(checkpoint_map(1:2, env$f, checkpoint_dir = dir))
  expect_equal(unname(unlist(r2)), c(12, 14))

  local(helper <- function(x) x - offset, envir = env)
  r3 <- suppressMessages(checkpoint_map(1:2, env$f, checkpoint_dir = dir))
  expect_equal(unname(unlist(r3)), c(-8, -6))
})

test_that("an unchanged closure reuses its checkpoints, and the hash ignores source references", {
  dir <- withr::local_tempdir()
  env <- new.env(parent = globalenv())
  assign("k", 2, envir = env)
  f_src <- withr::with_options(list(keep.source = TRUE), eval(parse(text = "function(x) {\n  # a comment\n  x * k\n}", keep.source = TRUE), env))
  f_nosrc <- withr::with_options(list(keep.source = FALSE), eval(parse(text = "function(x) {\n  x * k\n}", keep.source = FALSE), env))

  r1 <- checkpoint_map(1:2, f_src, checkpoint_dir = dir)
  files <- list.files(dir, full.names = TRUE)
  mtimes <- file.mtime(files)
  Sys.sleep(1.1)
  expect_silent(r2 <- checkpoint_map(1:2, f_nosrc, checkpoint_dir = dir))
  expect_identical(ckpt_fp(r1), ckpt_fp(r2))
  expect_equal(file.mtime(files), mtimes)
})

test_that("fingerprint_ignore leaves a volatile captured value out", {
  dir <- withr::local_tempdir()
  env <- new.env(parent = globalenv())
  assign("stamp", 1, envir = env)
  f <- local(function(x) {
    force(stamp)
    x + 1
  }, envir = env)

  r1 <- checkpoint_map(1:2, f, checkpoint_dir = dir, fingerprint_ignore = "stamp")
  assign("stamp", 2, envir = env)
  r2 <- checkpoint_map(1:2, f, checkpoint_dir = dir, fingerprint_ignore = "stamp")
  expect_identical(ckpt_fp(r1), ckpt_fp(r2))

  # Without it the change recomputes.
  r3 <- suppressMessages(checkpoint_map(1:2, f, checkpoint_dir = dir))
  expect_false(identical(ckpt_fp(r1), ckpt_fp(r3)))

  expect_error(checkpoint_map(1:2, f, fingerprint_ignore = 1), "fingerprint_ignore")
})

test_that("state .f writes with <<- and captured environments do not defeat the cache", {
  dir <- withr::local_tempdir()
  env <- new.env(parent = globalenv())
  local({
    calls <- 0
    cache <- new.env()
    f <- function(x) {
      calls <<- calls + 1
      cache$last <- x
      x * 2
    }
  }, envir = env)
  checkpoint_map(1:3, env$f, checkpoint_dir = dir)
  expect_equal(env$calls, 3)
  expect_silent(res <- checkpoint_map(1:3, env$f, checkpoint_dir = dir))
  expect_equal(env$calls, 3)
  expect_equal(unname(unlist(res)), c(2, 4, 6))
  expect_identical(superassigned_names(quote({a <<- 1; b$x <<- 2; c[[1]] <<- 3})), c("a", "b", "c"))
})

test_that("a user-supplied fingerprint still replaces the default entirely", {
  dir <- withr::local_tempdir()
  env <- new.env(parent = globalenv())
  assign("k", 2, envir = env)
  f <- local(function(x) x * k, envir = env)
  r1 <- checkpoint_map(1:2, f, checkpoint_dir = dir, fingerprint = "fixed")
  assign("k", 3, envir = env)
  r2 <- checkpoint_map(1:2, f, checkpoint_dir = dir, fingerprint = "fixed")
  # Caller's responsibility: the fixed fingerprint reuses the old results.
  expect_equal(unname(unlist(r2)), c(2, 4))
})

test_that("package functions called by .f are fingerprinted one level deep, base R skipped", {
  f <- function(x) stats::median(x) + sd(x) + mean(x)
  g <- function_globals_fingerprint(f)
  expect_true("pkg:stats::median" %in% names(g))
  expect_true("pkg:stats::sd" %in% names(g))
  expect_false(any(grepl("::mean$", names(g))))
  # Stable across calls and sorted.
  expect_identical(g, function_globals_fingerprint(f))
  expect_identical(names(g), sort(names(g)))

  # A package function aliased in the global environment is still recorded
  # as the package's function.
  env <- new.env(parent = globalenv())
  assign("my_median", stats::median, envir = env)
  g2 <- function_globals_fingerprint(local(function(x) my_median(x), envir = env))
  expect_identical(names(g2), "pkg:stats::my_median")

  # A function's code is what is hashed.
  expect_false(identical(fingerprint_value_hash(function(x) x), fingerprint_value_hash(function(x) x + 1)))
})

test_that("a function passed in ... is hashed by code, not by its serialized source", {
  dir <- withr::local_tempdir()
  tf1 <- withr::with_options(list(keep.source = TRUE), eval(parse(text = "function(v) v * 2 # one", keep.source = TRUE), globalenv()))
  tf2 <- withr::with_options(list(keep.source = TRUE), eval(parse(text = "function(v) v * 2 # two", keep.source = TRUE), globalenv()))
  r1 <- checkpoint_map(1:2, function(x, tr) tr(x), tr = tf1, checkpoint_dir = dir)
  r2 <- checkpoint_map(1:2, function(x, tr) tr(x), tr = tf2, checkpoint_dir = dir)
  expect_identical(ckpt_fp(r1), ckpt_fp(r2))
  r3 <- suppressMessages(checkpoint_map(1:2, function(x, tr) tr(x), tr = function(v) v * 3, checkpoint_dir = dir))
  expect_equal(unname(unlist(r3)), c(3, 6))
})

test_that("keys that sanitise to the same name get distinct checkpoint files", {
  dir <- withr::local_tempdir()
  res <- checkpoint_map(list(1, 2), function(x) x * 10, key = c("a/b", "a_b"), checkpoint_dir = dir)
  expect_equal(unname(unlist(res)), c(10, 20))
  files <- list.files(dir, pattern = "^ckpt_")
  expect_length(files, 2L)
  expect_true("ckpt_a_b.rds" %in% files)

  # Reloaded from their own files.
  res2 <- checkpoint_map(list(1, 2), function(x) x * 10, key = c("a/b", "a_b"), checkpoint_dir = dir)
  expect_equal(unname(unlist(res2)), c(10, 20))

  expect_identical(checkpoint_safe_keys(c("ok", "a/b")), c("ok", paste0("a_b_", substr(as.character(openssl::sha256("a/b")), 1, 8))))
})

test_that("duplicate or case-only-different keys are an error with a checkpoint_dir", {
  dir <- withr::local_tempdir()
  expect_error(
    checkpoint_map(list(1, 2), identity, key = c("x", "x"), checkpoint_dir = dir),
    "collide: 'x'"
  )
  expect_error(
    checkpoint_map(list(A = 1, a = 2), identity, checkpoint_dir = dir),
    "collide: 'A', 'a'"
  )
  # Without a checkpoint_dir there are no files, so no error.
  expect_equal(unname(unlist(checkpoint_map(list(1, 2), identity, key = c("x", "x")))), c(1, 2))
})

test_that("splits of repeated CV get distinct ids", {
  rs <- tibble::tibble(splits = list(NULL, NULL, NULL, NULL),
                       id = c("Repeat1", "Repeat1", "Repeat2", "Repeat2"),
                       id2 = c("Fold1", "Fold2", "Fold1", "Fold2"))
  ids <- resample_split_ids(rs)
  expect_identical(ids, c("Repeat1_Fold1", "Repeat1_Fold2", "Repeat2_Fold1", "Repeat2_Fold2"))
  expect_identical(resample_split_ids(tibble::tibble(splits = list(NULL, NULL), id = c("Fold1", "Fold2"))), c("Fold1", "Fold2"))
})

test_that("checkpoint schema history is consistent with checkpoint_schema_version() and NEWS", {
  h <- checkpoint_schema_history()
  expect_identical(names(h), c("schema", "since", "reason"))
  # Consecutive integers from 1; versions never go backwards; reasons given.
  expect_identical(h$schema, as.character(seq_len(nrow(h))))
  expect_false(is.unsorted(numeric_version(h$since)))
  expect_true(all(nzchar(h$reason)))
  expect_identical(checkpoint_schema_version(), h$schema[[nrow(h)]])
  # The schema never claims a future package version.
  expect_true(numeric_version(h$since[[nrow(h)]]) <= numeric_version(templecbe_version()))

  news <- c(
    tryCatch(testthat::test_path("../../NEWS.md"), error = function(e) ""),
    system.file("NEWS.md", package = "TempleCBE")
  )
  news <- news[nzchar(news) & file.exists(news)]
  skip_if(length(news) == 0L, "NEWS.md not available")
  lines <- readLines(news[[1]], warn = FALSE)

  # Every bump after the first is announced in NEWS ("Checkpoint schema N"),
  # in the section of the version that introduced it ...
  heads <- grep("^# TempleCBE ", lines)
  section_of <- function(ver) {
    i <- heads[sub("^# TempleCBE ([0-9.]+).*$", "\\1", lines[heads]) == ver]
    if (length(i) == 0L) return(character())
    end <- c(heads[heads > i[1]], length(lines) + 1L)[1] - 1L
    lines[i[1]:end]
  }
  for (r in seq_len(nrow(h))[-1]) {
    expect_true(
      any(grepl(paste0("Checkpoint schema ", h$schema[[r]], "\\b"), section_of(h$since[[r]]))),
      label = sprintf("NEWS section %s announces 'Checkpoint schema %s'", h$since[[r]], h$schema[[r]])
    )
  }
  # ... and NEWS announces no schema that the history does not record.
  announced <- unique(sub(".*Checkpoint schema ([0-9]+).*", "\\1", grep("Checkpoint schema [0-9]+", lines, value = TRUE)))
  expect_true(all(announced %in% h$schema), label = "every NEWS 'Checkpoint schema N' has a row in checkpoint_schema_history()")
})
