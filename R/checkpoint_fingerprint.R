# ==============================================================================
# Checkpoint fingerprint helpers: function code + captured values, safe keys
# ==============================================================================

#' Source-Free Text of a Function's Code
#'
#' Deparses `f` without its source references, so the text does not depend on
#' `options(keep.source)` (interactive sessions keep source, `Rscript` does not)
#' or on comments and spacing. A primitive deparses to its `.Primitive()` call.
#'
#' @param f A function.
#' @return A length-one character string.
#' @keywords internal
#' @noRd
function_code_repr <- function(f) {
  if (!is.primitive(f)) f <- utils::removeSource(f)
  paste(deparse(f, control = c("keepNA", "keepInteger", "niceNames", "showAttributes")), collapse = "\n")
}

#' SHA-256 of a Value, With Functions Normalised
#'
#' A function is hashed by [function_code_repr()] (a serialized closure carries
#' its source references, which change between sessions); anything else by its
#' serialization.
#'
#' @param x Any R value.
#' @return A length-one character string.
#' @keywords internal
#' @noRd
fingerprint_value_hash <- function(x) {
  raw <- if (is.function(x)) charToRaw(function_code_repr(x)) else serialize(x, NULL)
  paste0(as.character(openssl::sha256(raw)), collapse = "")
}

#' `pkg::name` and `pkg:::name` References in an Expression
#'
#' @param expr A language object (a function body).
#' @return Character vector of `"pkg::name"` strings.
#' @keywords internal
#' @noRd
namespaced_references <- function(expr) {
  state <- new.env(parent = emptyenv())
  state$found <- character()
  walk <- function(e) {
    if (is.call(e) || is.pairlist(e) || is.expression(e)) {
      if (is.call(e) && length(e) == 3L &&
            (identical(e[[1]], as.name("::")) || identical(e[[1]], as.name(":::")))) {
        state$found <- c(state$found, paste0(as.character(e[[2]]), "::", as.character(e[[3]])))
        return(invisible())
      }
      parts <- as.list(e)
      for (i in seq_along(parts)) {
        # A missing argument (e.g. `x[, 1]`) is the empty symbol: skip it
        # without evaluating it.
        if (is.symbol(parts[[i]]) && !nzchar(as.character(parts[[i]]))) next
        walk(parts[[i]])
      }
    }
    invisible()
  }
  walk(expr)
  unique(state$found)
}

#' Names a Function Body Assigns With `<<-`
#'
#' The root variable of each superassignment (`n <<- n + 1`,
#' `log$x <<- 1`): state the function writes, not an input to its result.
#'
#' @param expr A language object (a function body).
#' @return Character vector of names.
#' @keywords internal
#' @noRd
superassigned_names <- function(expr) {
  state <- new.env(parent = emptyenv())
  state$found <- character()
  root_name <- function(lhs) {
    while (is.call(lhs)) lhs <- lhs[[2]]
    if (is.symbol(lhs)) as.character(lhs) else NULL
  }
  walk <- function(e) {
    if (is.call(e) || is.pairlist(e) || is.expression(e)) {
      if (is.call(e) && identical(e[[1]], as.name("<<-")) && length(e) == 3L) {
        state$found <- c(state$found, root_name(e[[2]]))
      }
      parts <- as.list(e)
      for (i in seq_along(parts)) {
        if (is.symbol(parts[[i]]) && !nzchar(as.character(parts[[i]]))) next
        walk(parts[[i]])
      }
    }
    invisible()
  }
  walk(expr)
  unique(state$found)
}

#' Environment in Which a Name Is Bound, Searching From `env`
#'
#' @return The environment, or `NULL` when the name is unbound.
#' @keywords internal
#' @noRd
binding_home <- function(name, env) {
  while (!identical(env, emptyenv())) {
    if (exists(name, envir = env, inherits = FALSE)) return(env)
    env <- parent.env(env)
  }
  NULL
}

#' Package Name of a Namespace or Attached Package Environment
#'
#' @return The package name, or `NULL` for any other environment.
#' @keywords internal
#' @noRd
package_env_name <- function(env) {
  if (isNamespace(env)) return(getNamespaceName(env)[[1]])
  nm <- environmentName(env)
  if (startsWith(nm, "package:")) return(sub("^package:", "", nm))
  NULL
}

#' Fingerprint of the Values a Function Captures
#'
#' Collects what a function uses from outside its own body, so that a change
#' to it changes a checkpoint fingerprint:
#'
#' * Each free variable of `f` (found by [codetools::findGlobals()]) is looked
#'   up from `environment(f)`. A value bound in the global environment or in an
#'   enclosing closure frame is hashed; when it is itself a function, its code
#'   is hashed and its own free variables are followed in turn (up to
#'   `max_depth` levels).
#' * A function or value from a package namespace (found as a free variable or
#'   written `pkg::name`) is hashed by its code, one level deep: a change to
#'   that function's body changes the fingerprint, a change only to a helper it
#'   calls does not. Base R is skipped.
#'
#' Names in `ignore`, and names `f` assigns with `<<-` (state it writes, such
#' as a call counter), are left out. A captured environment (or R6 object) is
#' recorded as present but its contents are not hashed, since it usually holds
#' mutable state. A value that cannot be fetched (a promise that errors) is
#' recorded as unavailable.
#'
#' @param f A function.
#' @param ignore Character vector of names to leave out.
#' @param max_depth Maximum depth of captured functions to follow.
#' @return A named list of hashes, sorted by name, stable across sessions.
#' @keywords internal
#' @noRd
function_globals_fingerprint <- function(f, ignore = character(), max_depth = 5L) {
  state <- new.env(parent = emptyenv())
  state$out <- list()
  state$visited <- character()
  base_envs <- list(baseenv(), .BaseNamespaceEnv)
  is_base <- function(env) any(vapply(base_envs, identical, logical(1), env))

  record_package <- function(pkg, name, value_fun) {
    if (identical(pkg, "base") || name %in% ignore) return(invisible())
    key <- paste0("pkg:", pkg, "::", name)
    if (!is.null(state$out[[key]])) return(invisible())
    state$out[[key]] <- tryCatch(fingerprint_value_hash(value_fun()), error = function(e) "<unavailable>")
    invisible()
  }

  visit <- function(fn, path, depth) {
    if (!is.function(fn) || is.primitive(fn) || depth > max_depth) return(invisible())
    addr <- rlang::obj_address(fn)
    if (addr %in% state$visited) return(invisible())
    state$visited <- c(state$visited, addr)
    env <- environment(fn)
    if (is.null(env)) return(invisible())

    globs <- tryCatch(codetools::findGlobals(fn, merge = TRUE), error = function(e) character())
    globs <- setdiff(sort(unique(globs)), c(ignore, superassigned_names(body(fn))))
    for (g in globs) {
      home <- binding_home(g, env)
      if (is.null(home) || is_base(home)) next
      got <- tryCatch(
        list(ok = TRUE, value = get(g, envir = home, inherits = FALSE)),
        error = function(e) list(ok = FALSE)
      )
      val <- got$value
      # A package function is classified by its own namespace wherever it is
      # bound (an imports environment, an alias in the global environment).
      if (isTRUE(got$ok) && is.function(val)) {
        if (is.primitive(val)) next
        fenv <- environment(val)
        fpkg <- if (!is.null(fenv)) package_env_name(fenv) else NULL
        if (!is.null(fpkg)) {
          record_package(fpkg, g, function() val)
          next
        }
      }
      pkg <- package_env_name(home)
      if (!is.null(pkg)) {
        record_package(pkg, g, function() get(g, envir = home, inherits = FALSE))
        next
      }
      key <- paste0(path, "$", g)
      if (!isTRUE(got$ok)) {
        state$out[[key]] <- "<unavailable>"
        next
      }
      # An environment (or R6 object) usually holds mutable state -- a cache,
      # a counter, a logger -- so its contents are not hashed.
      if (is.environment(val)) {
        state$out[[key]] <- "<environment>"
        next
      }
      state$out[[key]] <- fingerprint_value_hash(val)
      if (is.function(val)) visit(val, key, depth + 1L)
    }

    for (ref in namespaced_references(body(fn))) {
      parts <- strsplit(ref, "::", fixed = TRUE)[[1]]
      record_package(parts[1], parts[2], function() get(parts[2], envir = asNamespace(parts[1]), inherits = FALSE))
    }
    invisible()
  }

  visit(f, ".f", 0L)
  if (length(state$out) == 0L) return(list())
  state$out[order(names(state$out))]
}

#' File-Safe, Unique Checkpoint Keys
#'
#' Replaces characters outside `[A-Za-z0-9._-]` with `_`. A key that had to be
#' changed gets a short hash of the original appended, so `"a/b"` and `"a_b"`
#' map to different files. With `check_unique = TRUE`, keys that would still
#' share a file -- duplicates, or keys differing only in case, which share a
#' file on the case-insensitive file systems of Windows and macOS -- are an
#' error naming them.
#'
#' @param keys Character vector of keys.
#' @param fn Calling function's name, for messages.
#' @param what What the keys are, for messages.
#' @param check_unique Logical; error on colliding keys.
#' @return Character vector of file-safe keys, same length as `keys`.
#' @keywords internal
#' @noRd
checkpoint_safe_keys <- function(keys, fn = "checkpoint_map", what = "key", check_unique = TRUE) {
  keys <- as.character(keys)
  if (check_unique && (anyNA(keys) || any(!nzchar(keys)))) {
    stop(sprintf("%s(): every %s must be a non-missing, non-empty string.", fn, what), call. = FALSE)
  }
  safe <- gsub("[^A-Za-z0-9._-]", "_", keys)
  changed <- !is.na(keys) & safe != keys
  if (any(changed)) {
    safe[changed] <- paste0(safe[changed], "_", substr(as.character(openssl::sha256(keys[changed])), 1L, 8L))
  }
  if (check_unique) {
    folded <- tolower(safe)
    clash <- folded %in% folded[duplicated(folded)]
    if (any(clash)) {
      stop(sprintf(
        "%s(): %ss must give distinct checkpoint files (case is ignored, as on Windows and macOS), but these collide: %s.",
        fn, what, paste(sprintf("'%s'", unique(keys[clash])), collapse = ", ")
      ), call. = FALSE)
    }
  }
  safe
}

#' Unique Identifier of Each Split of an rset
#'
#' Pastes every `id` column (`id`, `id2`, ...) so the splits of repeated
#' cross-validation (`id = "Repeat1"`, `id2 = "Fold1"`) get distinct ids.
#'
#' @param resamples An rset.
#' @return Character vector, one per split.
#' @keywords internal
#' @noRd
resample_split_ids <- function(resamples) {
  id_cols <- grep("^id[0-9]*$", names(resamples), value = TRUE)
  if (length(id_cols) == 0L) return(sprintf("Resample%02d", seq_len(nrow(resamples))))
  do.call(paste, c(lapply(id_cols, function(col) as.character(resamples[[col]])), sep = "_"))
}
