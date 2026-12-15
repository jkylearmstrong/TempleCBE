#' Installed TempleCBE version
#'
#' Single source of truth for the package version recorded in run metadata,
#' reports and checkpoint provenance. Reads the installed (or `load_all()`ed)
#' package description, so it never needs editing at release time.
#'
#' @return A length-one character string, or `"unknown"` if the version cannot
#'   be resolved.
#' @noRd
templecbe_version <- function() {
  tryCatch(
    as.character(utils::packageVersion("TempleCBE")),
    error = function(e) "unknown"
  )
}

#' Checkpoint schema version
#'
#' Part of every checkpoint fingerprint in place of the package version. Bump it
#' by hand only when a change alters what a cached checkpoint contains or means
#' (new result structure, changed algorithm or default that affects numbers)
#' *without* changing the fingerprint payload itself; a change to the payload
#' already invalidates old checkpoints. Releases that do not change computed
#' results leave it alone, so cached long-running work stays valid across docs,
#' API-alias and tooling releases. The package version is still recorded in
#' checkpoint metadata for provenance.
#'
#' The value is the last row of [checkpoint_schema_history()]. To bump, add a
#' row there and a NEWS bullet that says "Checkpoint schema N" (N the new
#' value); `tests/testthat/test-checkpoint-schema.R` checks that the two agree.
#'
#' @return A length-one character string.
#' @noRd
checkpoint_schema_version <- function() {
  h <- checkpoint_schema_history()
  h$schema[[nrow(h)]]
}

#' Checkpoint schema history
#'
#' One row per checkpoint schema version: the value, the package version that
#' introduced it and why. Append a row to bump the schema (see
#' [checkpoint_schema_version()]); never edit or remove a row.
#'
#' @return A data frame with character columns `schema`, `since` and `reason`.
#' @noRd
checkpoint_schema_history <- function() {
  data.frame(
    schema = c("1"),
    since = c("0.6.1"),
    reason = c("Fingerprints carry a schema version instead of the package version."),
    stringsAsFactors = FALSE
  )
}
