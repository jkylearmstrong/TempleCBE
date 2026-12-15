#' Deliverable Packaging and Pipeline Artifact Auditing
#'
#' Functions to collect, organize, and package analytical deliverables
#' (rendered PDF/DOCX/HTML reports, data tables, and spreadsheets) into structured
#' client delivery archives based on pipeline stage hierarchies.
#'
#' @keywords internal
#' @name bundle_deliverables
NULL

#' Package Pipeline Deliverables into a Structured Zip Archive
#'
#' Traverses computational pipeline objects (or explicit file lists), gathers
#' all rendered reports and data deliverables, verifies existence on disk,
#' organizes them into stage-prefixed folders, and builds a distribution ZIP file.
#'
#' @param pipeline_objects A list of \code{FilePath} / \code{FileOutputs} objects (e.g. from the compute graph).
#'   The \code{stage} of each \code{FileOutputs} becomes a folder name in the archive: path separators and
#'   the characters a file name cannot hold on Windows become \code{-}, and leading or trailing dots, dashes
#'   and spaces are dropped (\code{"../x"} gives \code{"x"}).
#' @param output_formats Character vector of report formats to include (\code{"pdf"}, \code{"docx"}, \code{"html"}, or \code{"all"}).
#' @param data_deliverables Optional list or vector of \code{FilePath} objects or file paths for data spreadsheets/RDS files.
#' @param zip_path Destination path for the generated zip archive. If NULL, defaults to a timestamped archive.
#'   Deliverables that share a file name within a folder are kept, the later ones with a numeric
#'   suffix (and a warning), rather than overwriting each other.
#' @param include_pipeline_graph Logical; whether to include static/interactive pipeline DAG graphs (default: TRUE).
#' @param stamp Logical, `Date`, or character string (default `FALSE`). When
#'   `TRUE`, appends the current date (`YYYY-MM-DD`) to the archive name (and
#'   records `attr(path, "stamp")`). A custom date or version string (e.g.
#'   `"2026-10-17"`) may also be supplied.
#' @return Absolute path to the generated zip file.
#' @seealso [diff_deliverables()], [audit_report_deliverables()]
#' @export
package_deliverables <- function(pipeline_objects = list(),
                                 output_formats = c("pdf", "docx"),
                                 data_deliverables = list(),
                                 zip_path = NULL,
                                 include_pipeline_graph = TRUE,
                                 stamp = FALSE) {
  if (!is.character(output_formats) || length(output_formats) == 0L || anyNA(output_formats) || any(!nzchar(output_formats))) {
    stop("`output_formats` must be a non-empty character vector of report formats.", call. = FALSE)
  }
  output_formats <- tolower(output_formats)
  unknown_fmts <- setdiff(output_formats, c("pdf", "docx", "html", "all"))
  if (length(unknown_fmts) > 0L) {
    stop("Unknown output format(s) in `output_formats`: ", paste(unknown_fmts, collapse = ", "),
         ". Known formats: pdf, docx, html, all.", call. = FALSE)
  }
  if ("all" %in% output_formats) {
    output_formats <- c("pdf", "docx", "html")
  }

  stamp_str <- NULL
  if (isTRUE(stamp)) {
    stamp_str <- format(Sys.Date(), "%Y-%m-%d")
  } else if (inherits(stamp, c("Date", "POSIXt"))) {
    stamp_str <- format(stamp[1], "%Y-%m-%d")
  } else if (is.character(stamp) && length(stamp) == 1L && nzchar(stamp)) {
    stamp_str <- gsub("[^A-Za-z0-9._-]", "_", stamp)
  }

  if (is.null(zip_path)) {
    suffix <- if (!is.null(stamp_str)) stamp_str else format(Sys.time(), "%Y%m%d_%H%M%S")
    zip_path <- file.path(
      tempdir(),
      sprintf("CBE_Deliverables_%s.zip", suffix)
    )
  } else if (!is.null(stamp_str)) {
    stem <- tools::file_path_sans_ext(basename(zip_path))
    ext <- tools::file_ext(zip_path)
    if (!nzchar(ext)) ext <- "zip"
    if (!endsWith(stem, paste0("_", stamp_str))) {
      stem <- paste0(stem, "_", stamp_str)
    }
    zip_path <- file.path(dirname(zip_path), paste0(stem, ".", ext))
  }
  # zip::zip(root = ) resolves a relative `zipfile` against `root` -- the staging
  # folder, which is deleted below -- so the archive would be silently destroyed.
  # Resolve against the caller's working directory up front.
  zip_path <- file.path(normalizePath(dirname(zip_path), winslash = "/", mustWork = FALSE), basename(zip_path))
  # the archive's folder may not exist yet (a new "deliverables/2026-11-11", say)
  dir.create(dirname(zip_path), recursive = TRUE, showWarnings = FALSE)

  # A name of its own from tempfile(): a name built from the clock (to the
  # second) was shared by two calls in the same second, and the second call
  # deleted the staging folder the first was still filling.
  temp_staging <- tempfile("stage_")
  dir.create(temp_staging, recursive = TRUE)
  # Removed on every way out, including a zip::zip() that fails. remove_dir_tree()
  # (not unlink()) so a junction in the staging folder is removed as a link.
  on.exit(remove_dir_tree(temp_staging), add = TRUE)

  state <- new.env(parent = emptyenv())
  state$copied_files <- character(0)
  # Copies one deliverable into the staging folder and records it; a copy that
  # fails is said so and does not count as packaged.
  stage_deliverable <- function(from, dest) {
    if (!dir.exists(from) && isTRUE(suppressWarnings(file.copy(from, dest, overwrite = TRUE)))) {
      state$copied_files <- c(state$copied_files, dest)
    } else {
      warning("Could not copy '", from, "' into the archive; it is left out.", call. = FALSE)
    }
  }

  # 1. Gather Reports from Pipeline
  for (obj in pipeline_objects) {
    if (inherits(obj, "FileOutputs") && obj@renders) {
      # a source with no extension has no output name to derive: swapping its
      # (absent) extension would leave the source path itself, and the source
      # would be packaged as if it were a rendered report
      if (!nzchar(tools::file_ext(obj@path))) {
        warning("Skipping '", obj@name, "': its source '", obj@path, "' has no file extension, so no rendered output can be found for it.", call. = FALSE)
        next
      }
      dest_stage <- file.path(temp_staging, safe_stage_dir(obj@stage, "Reports"))
      if (!dir.exists(dest_stage)) dir.create(dest_stage, recursive = TRUE)

      for (fmt in output_formats) {
        # the extension a format writes is not always the format's name
        # (revealjs writes .html, beamer writes .pdf)
        fmt_ext <- .format_extension(fmt)
        if (is.na(fmt_ext)) fmt_ext <- fmt
        expected_path <- sub("\\.[^.]+$", paste0(".", fmt_ext), obj@path)
        if (file.exists(expected_path)) {
          dest_file <- unique_staging_path(dest_stage, basename(expected_path), state$copied_files)
          stage_deliverable(expected_path, dest_file)
        }
      }
    }
  }

  # 2. Gather Data Deliverables
  if (length(data_deliverables) > 0) {
    data_dest <- file.path(temp_staging, "00_Data_Deliverables")
    if (!dir.exists(data_dest)) dir.create(data_dest, recursive = TRUE)

    for (item in data_deliverables) {
      p <- if (inherits(item, "FilePath")) item@path else as.character(item)
      if (file.exists(p)) {
        dest_file <- unique_staging_path(data_dest, basename(p), state$copied_files)
        stage_deliverable(p, dest_file)
      }
    }
  }

  if (length(state$copied_files) == 0) {
    warning("No deliverable files found on disk to package.")
    return(invisible(NULL))
  }

  # 3. Create Zip Archive
  if (!requireNamespace("zip", quietly = TRUE)) {
    stop("Package 'zip' is required for package_deliverables().", call. = FALSE)
  }

  zip::zip(
    zipfile = zip_path,
    files = list.files(temp_staging, full.names = FALSE, recursive = FALSE),
    root = temp_staging
  )

  if (!is.null(stamp_str)) {
    attr(zip_path, "stamp") <- stamp_str
  }

  message(sprintf("Successfully packaged %d files into: %s", length(state$copied_files), zip_path))
  invisible(zip_path)
}

# A staging folder holds one file per name, so two deliverables sharing a file
# name (data/a/results.xlsx and data/b/results.xlsx) would silently overwrite
# each other -- while still being counted as two packaged files. The later one
# gets a numeric suffix instead (compared case-insensitively, as on Windows and
# macOS file systems).
#' @keywords internal
#' @noRd
unique_staging_path <- function(dir, name, taken) {
  dest <- file.path(dir, name)
  if (!(tolower(dest) %in% tolower(taken))) {
    return(dest)
  }
  stem <- tools::file_path_sans_ext(name)
  ext <- tools::file_ext(name)
  k <- 2L
  repeat {
    candidate <- file.path(dir, paste0(stem, "_", k, if (nzchar(ext)) paste0(".", ext)))
    if (!(tolower(candidate) %in% tolower(taken))) break
    k <- k + 1L
  }
  warning("Two deliverables share the file name '", name, "'; the later one is packaged as '",
          basename(candidate), "'.", call. = FALSE)
  candidate
}

# A stage name becomes a folder inside the staging directory, so it must not be
# able to leave it: "../../x" would write outside the build folder while the zip
# lacked the file. Path separators and the characters Windows forbids in a file
# name (: * ? " < > |), and control characters, become "-"; leading and trailing
# dots, dashes and spaces go (no "." or ".." folder, no hidden folder). Spaces
# and non-ASCII letters are kept, so ordinary names such as "01 Results" stay as
# they are. An empty result falls back to `default`.
#' @keywords internal
#' @noRd
safe_stage_dir <- function(stage, default) {
  stage <- if (length(stage) != 1L || is.na(stage)) "" else as.character(stage)
  stage <- gsub("[\\\\/:*?\"<>|[:cntrl:]]+", "-", stage)
  stage <- gsub("^[-. ]+|[-. ]+$", "", stage)
  if (nzchar(stage)) stage else default
}

#' Audit Deliverable File Tokens in Analysis Scripts
#'
#' Scans source Quarto and R scripts to extract read/write file references and
#' verify whether declared data and report deliverables exist on disk.
#'
#' @param analysis_path Directory containing Quarto (.qmd) and R (.R) scripts.
#' @param file_pattern Regular expression matching deliverable extensions (default: \code{"\\.(xlsx|rds|pdf|docx|html)$"}).
#' @return A tibble summarizing referenced deliverable files, source lines, and on-disk existence.
#' @export
audit_report_deliverables <- function(analysis_path = ".", file_pattern = "\\.(xlsx|rds|pdf|docx|html)$") {
  script_files <- list.files(
    analysis_path,
    pattern = "\\.(qmd|R|Rmd)$",
    full.names = TRUE,
    recursive = TRUE
  )

  results <- list()

  for (f in script_files) {
    lines <- readLines(f, warn = FALSE)
    line_pattern <- sub("\\$$", "", file_pattern)
    match_idx <- grep(line_pattern, lines, ignore.case = TRUE)

    if (length(match_idx) > 0) {
      for (idx in match_idx) {
        line_txt <- lines[idx]
        tokens <- unlist(stringr::str_extract_all(line_txt, "['\"][^'\"]+\\.[a-zA-Z0-9]+['\"]"))
        clean_tokens <- gsub("['\"]", "", tokens)
        clean_tokens <- clean_tokens[grepl(file_pattern, clean_tokens, ignore.case = TRUE)]

        for (tok in clean_tokens) {
          results[[length(results) + 1]] <- tibble::tibble(
            script = f,
            line_number = idx,
            token = tok,
            exists_on_disk = file.exists(tok) || file.exists(file.path(analysis_path, tok))
          )
        }
      }
    }
  }

  if (length(results) == 0) {
    return(tibble::tibble(script = character(), line_number = integer(), token = character(), exists_on_disk = logical()))
  }

  dplyr::bind_rows(results)
}

#' Extract Paragraph Text Vector From a DOCX File
#'
#' @keywords internal
#' @noRd
.extract_docx_paragraphs <- function(docx_path) {
  if (!file.exists(docx_path) || dir.exists(docx_path)) {
    return(character())
  }
  tmp_dir <- tempfile("docx_diff_")
  dir.create(tmp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  ok <- tryCatch({
    if (requireNamespace("zip", quietly = TRUE)) {
      zip::unzip(docx_path, files = "word/document.xml", exdir = tmp_dir)
    } else {
      utils::unzip(docx_path, files = "word/document.xml", exdir = tmp_dir)
    }
    TRUE
  }, error = function(e) FALSE)

  xml_file <- file.path(tmp_dir, "word", "document.xml")
  if (!isTRUE(ok) || !file.exists(xml_file)) {
    # the archive cannot be opened, so its text is unknown: reading the raw
    # .docx as plain text (the old fallback) returned binary bytes as
    # "paragraphs". Returning NULL treats the file as binary instead.
    warning("Could not open '", docx_path, "' as a Word document; it is treated as a binary file.", call. = FALSE)
    return(NULL)
  }

  doc <- tryCatch(xml2::read_xml(xml_file), error = function(e) NULL)
  if (is.null(doc)) {
    warning("Could not parse the document XML of '", docx_path, "'; it is treated as a binary file.", call. = FALSE)
    return(NULL)
  }
  ns <- xml2::xml_ns(doc)
  # Strip tracked deletions, comment ranges, and deletion text so markup is ignored
  del_nodes <- tryCatch(
    if ("w" %in% names(ns)) {
      xml2::xml_find_all(doc, ".//w:del | .//w:commentRangeStart | .//w:commentRangeEnd", ns = ns)
    } else {
      xml2::xml_find_all(doc, ".//*[local-name()='del' or local-name()='commentRangeStart' or local-name()='commentRangeEnd']")
    },
    error = function(e) list()
  )
  if (length(del_nodes) > 0L) {
    xml2::xml_remove(del_nodes)
  }

  p_nodes <- tryCatch(
    if ("w" %in% names(ns)) xml2::xml_find_all(doc, ".//w:p", ns = ns) else xml2::xml_find_all(doc, ".//*[local-name()='p']"),
    error = function(e) list()
  )
  if (length(p_nodes) == 0L) {
    return(character())
  }
  texts <- vapply(p_nodes, function(nd) {
    t_nodes <- if ("w" %in% names(ns)) {
      xml2::xml_find_all(nd, ".//w:t", ns = ns)
    } else {
      xml2::xml_find_all(nd, ".//*[local-name()='t']")
    }
    if (length(t_nodes) == 0L) return("")
    trimws(paste(xml2::xml_text(t_nodes), collapse = ""))
  }, character(1))
  texts[nzchar(texts)]
}

#' Compare Two Deliverable Bundles and Diff DOCX Reports
#'
#' Compares two deliverable `.zip` archives (or directories) produced by
#' [package_deliverables()], identifying added, removed, unchanged, and modified
#' files. For Word (`.docx`) and text/HTML/Markdown reports, performs a
#' paragraph/line-level text diff so review notes can state which reports moved
#' and what text changed.
#'
#' @param old_zip Path to the baseline `.zip` deliverable archive (or directory).
#' @param new_zip Path to the updated `.zip` deliverable archive (or directory).
#' @return A tibble of class `cbe_deliverable_diff` with columns:
#'   `file` (relative path in the bundle), `status` (`"unchanged"`, `"modified"`,
#'   `"added"`, or `"removed"`), `hash_changed` (logical), `text_changed`
#'   (logical), `n_added` (integer count of added paragraphs/lines), `n_removed`
#'   (integer count of removed paragraphs/lines), `n_edited` (integer count of
#'   edited paragraphs), `n_unpaired` (integer count of paragraphs that could
#'   not be paired), `budget_exceeded` (logical; the paragraph pairing ran out
#'   of time, so the unpaired paragraphs are counted as added/removed but were
#'   not classified as edits), `diff_summary` (concise text summary of changes),
#'   `diff_lines` (list column of `-`/`+` diff lines), `section_summary`
#'   (list column of per-section counts) and `largest_changes` (list column of
#'   the largest paragraph changes). Every row carries every column (zeros,
#'   `FALSE` or an empty tibble where a count does not apply), so the table
#'   can be summed and filtered without `NA`.
#' @seealso [package_deliverables()]
#' @export
diff_deliverables <- function(old_zip, new_zip) {
  if (!is.character(old_zip) || length(old_zip) != 1L || !file.exists(old_zip)) {
    stop("`old_zip` must be an existing `.zip` file or directory path.", call. = FALSE)
  }
  if (!is.character(new_zip) || length(new_zip) != 1L || !file.exists(new_zip)) {
    stop("`new_zip` must be an existing `.zip` file or directory path.", call. = FALSE)
  }

  unpack_source <- function(src, prefix) {
    if (dir.exists(src)) {
      return(list(dir = normalizePath(src, winslash = "/"), cleanup = FALSE))
    }
    td <- tempfile(prefix)
    dir.create(td, recursive = TRUE, showWarnings = FALSE)
    # An entry such as "../x" or "/x" would be written outside `td` (zip slip).
    # zip::unzip also follows symbolic-link entries, so a link pointing outside
    # `td` plus a file written through it would escape the same way: links are
    # refused before anything is extracted (zip::zip_list reports the entry
    # type). utils::unzip has no such listing, and it does not create links
    # (it stores one as a regular file), so the extracted tree is scanned for
    # links afterwards instead, as defence in depth.
    has_zip <- requireNamespace("zip", quietly = TRUE)
    listing <- if (has_zip) zip::zip_list(src) else NULL
    entries <- if (has_zip) listing$filename else utils::unzip(src, list = TRUE)$Name
    entries <- gsub("\\\\", "/", entries)
    unsafe <- grepl("^(/|[A-Za-z]:)", entries) |
      vapply(strsplit(entries, "/", fixed = TRUE), function(parts) any(parts == ".."), logical(1))
    if (any(unsafe)) {
      stop(
        "'", src, "' has ", sum(unsafe), " entry(ies) with an absolute path or a '..' component (",
        paste(utils::head(entries[unsafe], 3), collapse = ", "), "); it was not extracted.",
        call. = FALSE
      )
    }
    if (has_zip && "type" %in% names(listing) && any(listing$type == "symlink")) {
      stop(
        "'", src, "' has ", sum(listing$type == "symlink"), " symbolic link entry/ies (",
        paste(utils::head(entries[listing$type == "symlink"], 3), collapse = ", "),
        "); it was not extracted, because a link pointing outside the folder would let a later entry escape it.",
        call. = FALSE
      )
    }
    if (has_zip) {
      zip::unzip(src, exdir = td)
    } else {
      utils::unzip(src, exdir = td)
    }
    # no link may be left in the extracted tree (a link the listing did not
    # report, or one made by the other backend): walk without descending into
    # a linked directory, so the scan itself cannot follow one out
    find_link <- function(dir) {
      for (e in list.files(dir, all.files = TRUE, recursive = FALSE, include.dirs = TRUE, no.. = TRUE)) {
        p <- file.path(dir, e)
        if (nzchar(Sys.readlink(p))) return(p)
        if (dir.exists(p)) {
          hit <- find_link(p)
          if (!is.null(hit)) return(hit)
        }
      }
      NULL
    }
    bad_link <- find_link(td)
    if (!is.null(bad_link)) {
      stop("'", src, "' left a symbolic link ('", bad_link, "') in the extracted files; the archive is rejected.", call. = FALSE)
    }
    list(dir = normalizePath(td, winslash = "/"), cleanup = TRUE)
  }

  old_u <- unpack_source(old_zip, "diff_old_")
  if (isTRUE(old_u$cleanup)) on.exit(unlink(old_u$dir, recursive = TRUE), add = TRUE)
  new_u <- unpack_source(new_zip, "diff_new_")
  if (isTRUE(new_u$cleanup)) on.exit(unlink(new_u$dir, recursive = TRUE), add = TRUE)

  list_rel <- function(root_dir) {
    f <- list.files(root_dir, recursive = TRUE, full.names = FALSE, include.dirs = FALSE)
    sort(gsub("\\\\", "/", f))
  }

  old_files <- list_rel(old_u$dir)
  new_files <- list_rel(new_u$dir)
  all_files <- sort(unique(c(old_files, new_files)))

  if (length(all_files) == 0L) {
    out <- tibble::tibble(
      file = character(),
      status = character(),
      hash_changed = logical(),
      text_changed = logical(),
      n_added = integer(),
      n_removed = integer(),
      n_edited = integer(),
      n_unpaired = integer(),
      budget_exceeded = logical(),
      diff_summary = character(),
      diff_lines = list(),
      section_summary = list(),
      largest_changes = list()
    )
    class(out) <- c("cbe_deliverable_diff", class(out))
    return(out)
  }

  extract_text_units <- function(fpath) {
    ext <- tolower(tools::file_ext(fpath))
    if (ext == "docx") {
      return(.extract_docx_paragraphs(fpath))
    }
    if (ext %in% c("txt", "md", "qmd", "rmd", "csv", "html")) {
      lines <- tryCatch(readLines(fpath, warn = FALSE), error = function(e) character())
      return(trimws(lines[nzchar(trimws(lines))]))
    }
    NULL
  }

  rows <- lapply(all_files, function(rel_f) {
    in_old <- rel_f %in% old_files
    in_new <- rel_f %in% new_files
    old_p <- file.path(old_u$dir, rel_f)
    new_p <- file.path(new_u$dir, rel_f)

    if (!in_old && in_new) {
      tu <- extract_text_units(new_p)
      n_add <- if (!is.null(tu)) length(tu) else 0L
      # every row carries the same columns (a caller summing n_added or
      # filtering on budget_exceeded must not find NA): an added file's
      # paragraphs are all unpaired, and a binary file has no text to change
      return(tibble::tibble(
        file = rel_f,
        status = "added",
        hash_changed = TRUE,
        text_changed = !is.null(tu) && length(tu) > 0L,
        n_added = as.integer(n_add),
        n_removed = 0L,
        n_edited = 0L,
        n_unpaired = as.integer(n_add),
        budget_exceeded = FALSE,
        diff_summary = "New deliverable added",
        diff_lines = list(if (!is.null(tu) && length(tu) > 0L) paste0("+ ", utils::head(tu, 20)) else character()),
        section_summary = list(tibble::tibble(section = character(), edited = integer(), added = integer(), removed = integer(), unpaired = integer())),
        largest_changes = list(tibble::tibble(section = character(), old = character(), new = character(), score = numeric()))
      ))
    }
    if (in_old && !in_new) {
      tu <- extract_text_units(old_p)
      n_rem <- if (!is.null(tu)) length(tu) else 0L
      return(tibble::tibble(
        file = rel_f,
        status = "removed",
        hash_changed = TRUE,
        text_changed = !is.null(tu) && length(tu) > 0L,
        n_added = 0L,
        n_removed = as.integer(n_rem),
        n_edited = 0L,
        n_unpaired = as.integer(n_rem),
        budget_exceeded = FALSE,
        diff_summary = "Deliverable removed",
        diff_lines = list(if (!is.null(tu) && length(tu) > 0L) paste0("- ", utils::head(tu, 20)) else character()),
        section_summary = list(tibble::tibble(section = character(), edited = integer(), added = integer(), removed = integer(), unpaired = integer())),
        largest_changes = list(tibble::tibble(section = character(), old = character(), new = character(), score = numeric()))
      ))
    }

    h_old <- .file_content_hash(old_p)
    h_new <- .file_content_hash(new_p)
    h_changed <- !identical(h_old, h_new)

    old_tu <- extract_text_units(old_p)
    new_tu <- extract_text_units(new_p)

    if (!is.null(old_tu) && !is.null(new_tu)) {
      t_changed <- !identical(old_tu, new_tu)
      if (!t_changed) {
        return(tibble::tibble(
          file = rel_f,
          status = "unchanged",
          hash_changed = h_changed,
          text_changed = FALSE,
          n_added = 0L,
          n_removed = 0L,
          n_edited = 0L,
          n_unpaired = 0L,
          budget_exceeded = FALSE,
          diff_summary = "No text changes",
          diff_lines = list(character()),
          section_summary = list(tibble::tibble(section = character(), edited = integer(), added = integer(), removed = integer(), unpaired = integer())),
          largest_changes = list(tibble::tibble(section = character(), old = character(), new = character(), score = numeric()))
        ))
      }

      # Pair paragraphs by similarity to distinguish edits from additions/deletions
      alignment <- pair_paragraphs_by_similarity(old_tu, new_tu)

      return(tibble::tibble(
        file = rel_f,
        status = "modified",
        hash_changed = h_changed,
        text_changed = TRUE,
        n_added = as.integer(alignment$n_added),
        n_removed = as.integer(alignment$n_removed),
        n_edited = as.integer(alignment$n_edited),
        n_unpaired = as.integer(alignment$n_unpaired %||% 0L),
        budget_exceeded = isTRUE(alignment$budget_exceeded),
        diff_summary = alignment$diff_summary,
        diff_lines = list(alignment$diff_lines),
        section_summary = list(alignment$section_summary),
        largest_changes = list(alignment$largest_changes)
      ))
    }

    # Binary file (e.g. PDF, XLSX, RDS)
    tibble::tibble(
      file = rel_f,
      status = if (h_changed) "modified" else "unchanged",
      hash_changed = h_changed,
      text_changed = h_changed,
      n_added = 0L,
      n_removed = 0L,
      n_edited = 0L,
      n_unpaired = 0L,
      budget_exceeded = FALSE,
      diff_summary = if (h_changed) "Binary file modified" else "Unchanged",
      diff_lines = list(character()),
      section_summary = list(tibble::tibble(section = character(), edited = integer(), added = integer(), removed = integer(), unpaired = integer())),
      largest_changes = list(tibble::tibble(section = character(), old = character(), new = character(), score = numeric()))
    )
  })

  out <- dplyr::bind_rows(rows)
  attr(out, "old_zip") <- old_zip
  attr(out, "new_zip") <- new_zip
  class(out) <- c("cbe_deliverable_diff", class(out))
  out
}

#' @rdname templecbe_methods
#' @export
print.cbe_deliverable_diff <- function(x, ...) {
  cat("TempleCBE Deliverable Bundle Comparison\n")
  cat("---------------------------------------\n")
  n_mod <- sum(x$status == "modified")
  n_add <- sum(x$status == "added")
  n_rem <- sum(x$status == "removed")
  n_unc <- sum(x$status == "unchanged")
  cat(sprintf("Summary: %d modified, %d added, %d removed, %d unchanged\n",
              n_mod, n_add, n_rem, n_unc))
  changed <- x[x$status != "unchanged", , drop = FALSE]
  if (nrow(changed) > 0L) {
    cat("\nChanged Deliverables:\n")
    for (i in seq_len(nrow(changed))) {
      cat(sprintf("  * [%s] %s: %s\n",
                  toupper(changed$status[i]), changed$file[i], changed$diff_summary[i]))
    }
  }
  invisible(x)
}



pair_paragraphs_by_similarity <- function(old_tu, new_tu, time_budget_sec = 6.0) {
  t_pair_start <- proc.time()["elapsed"]
  total_paras <- length(old_tu) + length(new_tu)
  if (total_paras > 1000L) {
    message(sprintf("Comparing %d paragraphs across sections...", total_paras))
  }

  norm_text <- function(s) {
    # Non-breaking space, zero-width space, soft hyphens
    s <- gsub("[\u00a0\u200b\u00ad]", " ", s, perl = TRUE)
    # Smart/curly quotes & apostrophes -> standard ASCII
    s <- gsub("[\u2018\u2019\u201a\u201b`]", "'", s, perl = TRUE)
    s <- gsub("[\u201c\u201d\u201e\u201f]", "\"", s, perl = TRUE)
    # Dashes -> hyphen
    s <- gsub("[\u2013\u2014\u2015]", "-", s, perl = TRUE)
    # Multiple whitespace -> single space
    s <- gsub("\\s+", " ", s, perl = TRUE)
    trimws(s)
  }

  is_heading <- function(s) {
    s <- trimws(s)
    grepl("^#{1,6}\\s+", s) ||
      (nchar(s) <= 80 && (grepl("^[A-Z0-9 ._-]+:$", s) || grepl("^(Table|Figure|Section|Chapter|Appendix)\\s+[0-9A-Za-z]", s, ignore.case = TRUE)))
  }

  get_sections <- function(lines) {
    curr_sec <- "Overview"
    secs <- character(length(lines))
    for (i in seq_along(lines)) {
      if (is_heading(lines[i])) {
        curr_sec <- sub("^#{1,6}\\s*", "", trimws(lines[i]))
      }
      secs[i] <- curr_sec
    }
    secs
  }

  old_sec <- get_sections(old_tu)
  new_sec <- get_sections(new_tu)

  norm_old <- norm_text(old_tu)
  norm_new <- norm_text(new_tu)

  matched_old <- rep(FALSE, length(old_tu))
  matched_new <- rep(FALSE, length(new_tu))

  # 1. Fast exact matching in O(N) using hash/split lookup on normalized text
  new_idx_by_str <- split(seq_along(norm_new), norm_new)
  new_ptr_by_str <- new.env(hash = TRUE, parent = emptyenv())
  for (s_val in names(new_idx_by_str)) {
    new_ptr_by_str[[s_val]] <- 1L
  }

  for (i in seq_along(norm_old)) {
    s_val <- norm_old[i]
    idxs <- new_idx_by_str[[s_val]]
    if (!is.null(idxs)) {
      ptr <- new_ptr_by_str[[s_val]]
      if (ptr <= length(idxs)) {
        best_j <- idxs[ptr]
        new_ptr_by_str[[s_val]] <- ptr + 1L
        matched_old[i] <- TRUE
        matched_new[best_j] <- TRUE
      }
    }
  }

  edited_pairs <- list()
  unmatched_old_idx <- which(!matched_old)
  unmatched_new_idx <- which(!matched_new)

  # 2. Similarity pairing for unmatched paragraphs:
  # Pair strictly within the same section, with precomputed tokens, sliding window, and time budget
  budget_exceeded <- FALSE

  if (length(unmatched_old_idx) > 0L && length(unmatched_new_idx) > 0L) {
    get_tokens <- function(s) {
      w <- unique(tolower(strsplit(s, "\\W+")[[1]]))
      w[nzchar(w)]
    }

    old_toks <- lapply(norm_old[unmatched_old_idx], get_tokens)
    names(old_toks) <- as.character(unmatched_old_idx)

    new_toks <- lapply(norm_new[unmatched_new_idx], get_tokens)
    names(new_toks) <- as.character(unmatched_new_idx)

    secs_in_old <- unique(old_sec[unmatched_old_idx])
    sim_scores <- list()

    for (sec in secs_in_old) {
      if (budget_exceeded) break

      if (as.numeric(proc.time()["elapsed"] - t_pair_start) > time_budget_sec) {
        budget_exceeded <- TRUE
        message("Paragraph pairing reached time budget; preserving remaining unmatched as unpaired.")
        break
      }

      sec_old <- unmatched_old_idx[old_sec[unmatched_old_idx] == sec]
      sec_new <- unmatched_new_idx[new_sec[unmatched_new_idx] == sec]
      if (length(sec_old) == 0L || length(sec_new) == 0L) next

      len_old <- length(sec_old)
      len_new <- length(sec_new)

      for (o_pos in seq_along(sec_old)) {
        if (budget_exceeded) break
        if (as.numeric(proc.time()["elapsed"] - t_pair_start) > time_budget_sec) {
          budget_exceeded <- TRUE
          message("Paragraph pairing reached time budget; preserving remaining unmatched as unpaired.")
          break
        }

        oi <- sec_old[o_pos]
        tok1 <- old_toks[[as.character(oi)]]
        if (length(tok1) == 0L) next

        target_pos <- max(1L, min(len_new, round((o_pos / len_old) * len_new)))
        window_size <- 25L
        cand_n_pos <- seq(max(1L, target_pos - window_size), min(len_new, target_pos + window_size))

        for (n_pos in cand_n_pos) {
          ni <- sec_new[n_pos]
          tok2 <- new_toks[[as.character(ni)]]
          if (length(tok2) == 0L) next

          int_len <- length(intersect(tok1, tok2))
          if (int_len == 0L) next
          union_len <- length(union(tok1, tok2))
          sim <- int_len / union_len

          if (sim >= 0.30) {
            pos_dist <- abs((o_pos / len_old) - (n_pos / len_new))
            tot_score <- sim + 0.10 + max(0, 0.10 - pos_dist * 0.10)
            sim_scores[[length(sim_scores) + 1L]] <- list(
              oi = oi, ni = ni, sim = sim, score = tot_score, sec = sec
            )
          }
        }
      }
    }

    if (length(sim_scores) > 0L) {
      scores_v <- vapply(sim_scores, function(x) x$score, numeric(1))
      sim_scores <- sim_scores[order(scores_v, decreasing = TRUE)]

      for (pair in sim_scores) {
        if (!matched_old[pair$oi] && !matched_new[pair$ni]) {
          matched_old[pair$oi] <- TRUE
          matched_new[pair$ni] <- TRUE
          old_s <- old_tu[pair$oi]
          new_s <- new_tu[pair$ni]
          change_mag <- abs(nchar(new_s) - nchar(old_s)) + round((1 - pair$sim) * max(nchar(old_s), nchar(new_s)))
          edited_pairs[[length(edited_pairs) + 1L]] <- list(
            old_idx = pair$oi,
            new_idx = pair$ni,
            section = pair$sec,
            old_text = old_s,
            new_text = new_s,
            sim = pair$sim,
            change_magnitude = change_mag
          )
        }
      }
    }
  }

  n_edited <- length(edited_pairs)

  if (budget_exceeded) {
    unmatched_unpaired_old <- which(!matched_old)
    unmatched_unpaired_new <- which(!matched_new)
    n_unpaired <- length(unmatched_unpaired_old) + length(unmatched_unpaired_new)
    # the unpaired paragraphs are added and removed all the same; only the
    # pairing (edit versus add/remove) is unknown, which n_unpaired records.
    # Reporting them as 0 understated the change: a caller summing n_added
    # and n_removed would miss every unpaired paragraph.
    unmatched_rem <- unmatched_unpaired_old
    unmatched_add <- unmatched_unpaired_new
    n_removed <- length(unmatched_rem)
    n_added <- length(unmatched_add)
  } else {
    unmatched_unpaired_old <- integer()
    unmatched_unpaired_new <- integer()
    n_unpaired <- 0L
    unmatched_rem <- which(!matched_old)
    unmatched_add <- which(!matched_new)
    n_removed <- length(unmatched_rem)
    n_added <- length(unmatched_add)
  }

  diff_lines <- character()
  for (ep in edited_pairs) {
    diff_lines <- c(diff_lines, paste0("- ", ep$old_text), paste0("+ ", ep$new_text))
  }
  if (budget_exceeded) {
    diff_lines <- c(diff_lines, sprintf("... [comparison budget exceeded; %d paragraphs unpaired] ...", n_unpaired))
  } else {
    for (ri in unmatched_rem) {
      diff_lines <- c(diff_lines, paste0("- ", old_tu[ri]))
    }
    for (ai in unmatched_add) {
      diff_lines <- c(diff_lines, paste0("+ ", new_tu[ai]))
    }
  }

  all_secs <- unique(c(
    vapply(edited_pairs, function(x) x$section, character(1)),
    if (budget_exceeded) old_sec[unmatched_unpaired_old] else old_sec[unmatched_rem],
    if (budget_exceeded) new_sec[unmatched_unpaired_new] else new_sec[unmatched_add]
  ))
  all_secs <- all_secs[nzchar(all_secs)]
  if (length(all_secs) == 0L) all_secs <- "Document Body"

  sec_df <- if (budget_exceeded) {
    tibble::tibble(
      section = all_secs,
      edited = vapply(all_secs, function(s) sum(vapply(edited_pairs, function(x) x$section == s, logical(1))), integer(1)),
      unpaired = vapply(all_secs, function(s) sum(old_sec[unmatched_unpaired_old] == s) + sum(new_sec[unmatched_unpaired_new] == s), integer(1)),
      added = vapply(all_secs, function(s) sum(new_sec[unmatched_add] == s), integer(1)),
      removed = vapply(all_secs, function(s) sum(old_sec[unmatched_rem] == s), integer(1))
    )
  } else {
    tibble::tibble(
      section = all_secs,
      edited = vapply(all_secs, function(s) sum(vapply(edited_pairs, function(x) x$section == s, logical(1))), integer(1)),
      unpaired = 0L,
      added = vapply(all_secs, function(s) sum(new_sec[unmatched_add] == s), integer(1)),
      removed = vapply(all_secs, function(s) sum(old_sec[unmatched_rem] == s), integer(1))
    )
  }

  # Filter substantive changes to avoid identical truncated prefixes
  substantive_pairs <- Filter(function(x) norm_old[x$old_idx] != norm_new[x$new_idx], edited_pairs)

  excerpt_diff <- function(s1, s2, max_len = 35L) {
    if (identical(s1, s2)) return(list(e1 = substr(s1, 1L, max_len), e2 = substr(s2, 1L, max_len)))
    c1 <- strsplit(s1, "")[[1]]
    c2 <- strsplit(s2, "")[[1]]
    min_len <- min(length(c1), length(c2))
    diff_pos <- which(c1[seq_len(min_len)] != c2[seq_len(min_len)])
    first_diff <- if (length(diff_pos) > 0L) diff_pos[1] else (min_len + 1L)
    start_pos <- max(1L, first_diff - 8L)
    prefix <- if (start_pos > 1L) "..." else ""
    list(
      e1 = paste0(prefix, substr(s1, start_pos, start_pos + max_len - 1L)),
      e2 = paste0(prefix, substr(s2, start_pos, start_pos + max_len - 1L))
    )
  }

  largest_df <- if (length(substantive_pairs) > 0L) {
    mags <- vapply(substantive_pairs, function(x) x$change_magnitude, numeric(1))
    ord <- order(mags, decreasing = TRUE)
    top_ep <- substantive_pairs[ord[seq_len(min(5L, length(ord)))]]
    tibble::tibble(
      section = vapply(top_ep, function(x) x$section, character(1)),
      old = vapply(top_ep, function(x) substr(x$old_text, 1L, 100L), character(1)),
      new = vapply(top_ep, function(x) substr(x$new_text, 1L, 100L), character(1)),
      score = vapply(top_ep, function(x) round(x$change_magnitude, 1), numeric(1))
    )
  } else {
    tibble::tibble(section = character(), old = character(), new = character(), score = numeric())
  }

  top_change_txt <- if (nrow(largest_df) > 0L) {
    ed <- excerpt_diff(largest_df$old[1], largest_df$new[1], 35L)
    sprintf(" (Largest in '%s': \"%s\" -> \"%s\")",
            largest_df$section[1], ed$e1, ed$e2)
  } else if (n_added > 0L) {
    sprintf(" (+ \"%s\")", substr(new_tu[unmatched_add[1]], 1L, 50L))
  } else if (n_removed > 0L) {
    sprintf(" (- \"%s\")", substr(old_tu[unmatched_rem[1]], 1L, 50L))
  } else {
    ""
  }

  diff_summary <- if (budget_exceeded) {
    unpaired_sec_count <- length(unique(c(old_sec[unmatched_unpaired_old], new_sec[unmatched_unpaired_new])))
    sprintf("%d edited paragraph(s); comparison budget exceeded (%d unpaired paragraph(s) across %d section(s))%s",
            n_edited, n_unpaired, unpaired_sec_count, top_change_txt)
  } else if (n_edited > 0L) {
    sprintf("%d edited, %d added, %d removed paragraph(s) across %d section(s)%s",
            n_edited, n_added, n_removed, nrow(sec_df), top_change_txt)
  } else {
    sprintf("+%d / -%d paragraph(s)%s", n_added, n_removed, top_change_txt)
  }

  list(
    n_edited = n_edited,
    n_added = n_added,
    n_removed = n_removed,
    n_unpaired = n_unpaired,
    budget_exceeded = budget_exceeded,
    diff_summary = diff_summary,
    diff_lines = diff_lines,
    section_summary = sec_df,
    largest_changes = largest_df
  )
}
