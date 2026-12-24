# Map Over Elements With Fingerprinted Checkpoints

A purrr/furrr-style mapping function that caches individual task results
to disk under cryptographic fingerprints. Tasks that have already been
evaluated into \`checkpoint_dir\` with a matching fingerprint are loaded
from disk and skipped. When \`shard = c(i, n)\` is supplied, only shard
\`i\` of \`n\` tasks is evaluated; other tasks are returned from disk if
available or as \`NULL\`.

## Usage

``` r
checkpoint_map(
  .x,
  .f,
  ...,
  checkpoint_dir = NULL,
  key = NULL,
  fingerprint = NULL,
  shard = NULL,
  checkpoint_mismatch = c("recompute", "overwrite", "error"),
  progress = FALSE,
  fingerprint_ignore = character()
)
```

## Arguments

- .x:

  A list, vector, or data frame of inputs to iterate over.

- .f:

  A function, specified or formula, to apply to each element of \`.x\`.

- ...:

  Additional arguments passed to \`.f\`.

- checkpoint_dir:

  Optional directory path where per-task \`.rds\` checkpoint files are
  stored. If \`NULL\`, executes normally without disk caching.
  Checkpoints are read back with \[readRDS()\], which can run code
  stored in a file: use a directory that only you (or a process you
  trust) can write to. A checkpoint that cannot be read, and a
  checkpoint that cannot be written (full disk, no permission), give a
  warning that names the file.

- key:

  Optional vector or function producing unique character keys for each
  element of \`.x\`. Defaults to names of \`.x\`, or \`item_0001\`,
  \`item_0002\`, etc. Each key names a checkpoint file: characters
  outside \`\[A-Za-z0-9.\_-\]\` are replaced by \`\_\` and a short hash
  of the original key is appended, so \`"a/b"\` and \`"a_b"\` get
  different files. With a \`checkpoint_dir\`, keys that would share a
  file (duplicates, or keys differing only in case, which collide on
  Windows and macOS) are an error.

- fingerprint:

  Optional character vector of pre-computed fingerprints per item, or a
  function \`function(x, ...)\` returning a fingerprint string. This
  replaces the default fingerprint entirely: use it when you need full
  control over what invalidates a checkpoint. See "Fingerprints" below
  for the default.

- shard:

  Optional integer vector \`c(i, n)\` or string \`"i/n"\` with \`1 \<= i
  \<= n\`: evaluate shard \`i\` of \`n\`. Anything else is an error.

- checkpoint_mismatch:

  Action when an existing checkpoint file has a mismatched fingerprint:
  \`"recompute"\` (default), \`"overwrite"\`, or \`"error"\`.

- progress:

  Logical (default \`FALSE\`). Display progress indication.

- fingerprint_ignore:

  Character vector of variable names to leave out of the default
  fingerprint's captured values (see "Fingerprints"): for a captured
  object that changes on every run without changing the results (a log
  connection, a timestamp, a progress counter), or one too large to
  hash. Ignored when \`fingerprint\` is supplied.

## Value

A list of evaluated (or loaded) results with names preserved from
\`.x\`.

## Fingerprints

A cached result is reused only when its fingerprint matches. By default
the fingerprint of item \`i\` is a SHA-256 hash of:

- \`.x\[\[i\]\]\` and the \`...\` arguments;

- the code of \`.f\` (formals and body, without comments or source
  references);

- the values \`.f\` captures: every free variable of \`.f\` that
  resolves to the global environment or to an enclosing function's frame
  (so \`k \<- 2; f \<- function(x) x \* k\` recomputes after \`k \<-
  3\`), followed through captured helper functions up to five levels
  deep. Variables \`.f\` assigns with \`\<\<-\` (a call counter) are
  state, not inputs, and are left out; a captured environment or R6
  object is not hashed by its contents;

- the code of package functions \`.f\` calls directly (by name or as
  \`pkg::fun\`), one level deep, base R excluded;

- the checkpoint schema version and the seed scheme.

It does not include the TempleCBE (or any other package) version, global
options, environment variables, files \`.f\` reads, the contents of
captured environments, or the internals of package functions beyond the
first level. When results depend on those, pass them in \`...\`, or
supply your own \`fingerprint\` (for example including
\`packageVersion("pkg")\` or a file's hash). The checkpoint schema
version is bumped by hand when a TempleCBE change alters what a cached
checkpoint contains or means; a release that does not leaves cached work
valid. Because \`serialize()\` output records the R version, upgrading R
also recomputes.

## See also

\[collect_checkpoints()\], \[clean_checkpoints()\],
\[tune_grid_checkpointed()\]

## Examples

``` r
# \donttest{
tmp <- file.path(tempdir(), "ckpt_map_demo")
res <- checkpoint_map(1:3, function(x) x^2, checkpoint_dir = tmp)
# Second run loads from disk instantaneously
res2 <- checkpoint_map(1:3, function(x) x^2, checkpoint_dir = tmp)
unlink(tmp, recursive = TRUE)
# }
```
