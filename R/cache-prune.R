#' Preview or remove duplicate temporary package archives
#'
#' Recheck the temporary duplicates from a cache audit. The default preview
#' leaves all files in place. Use the same audit for review and removal.
#'
#' @param audit A complete, trusted [revdep_cache_audit()] result. By default
#'   run an offline audit of the standard directories. Pass a saved audit to
#'   reuse its scan scope, records and list of candidate paths.
#' @param dry_run If `TRUE` (the default), report what would be removed. Set
#'   to `FALSE` to permanently remove eligible temporary files.
#' @inheritParams revdep_cache_audit
#'
#' @details Use only on idle caches. Include relevant saved plans and results
#'   in the audit. References from other scripts or unsaved work may be
#'   invisible. The function does not lock directories or running R sessions.
#'
#'   Both modes rediscover checkpoints, reread the audit's records and inspect
#'   the candidate archives and their non-temporary matches on disk. Both
#'   files must still have the audited SHA-256 digest. A newly referenced
#'   path, a hard-linked candidate, a symbolic link or a missing match is
#'   skipped. An unreadable record stops the operation before any removal.
#'   Only named files are removed, never entire directories. Removal is
#'   permanent and a partial run cannot be rolled back.
#'
#' @return A `revdep_cache_prune` list with a `summary` of counts and
#'   allocated bytes and a `files` table. Each row gives the candidate
#'   `path`, retained `duplicate_of`, audited hash and allocation, a `status`
#'   (`would_remove`, `removed`, `skipped` or `failed`) and a `reason` for
#'   skips or failures. Byte totals estimate space from file allocations.
#'
#' @seealso [revdep_cache_prune_sources()] for whole source repositories.
#' @examples
#' \dontrun{
#' audit <- revdep_cache_audit()
#' preview <- revdep_cache_prune(audit)
#' preview
#' head(preview$files)
#' }
#' @export
revdep_cache_prune <- function(
  audit = revdep_cache_audit(workers = workers, verbose = verbose),
  dry_run = TRUE,
  workers = 1L,
  verbose = FALSE
) {
  workers <- audit_workers(workers)
  verbose <- revdep_verbose(verbose)
  check_prune_request(audit, dry_run)
  archives <- audit$archives
  candidates <- archives[
    which(archives$temporary_duplicate),
    c(
      "path",
      "duplicate_of",
      "sha256",
      "allocated_bytes"
    )
  ]
  candidates$status <- rep("skipped", nrow(candidates))
  candidates$reason <- rep(NA_character_, nrow(candidates))
  if (nrow(candidates)) {
    paths <- c(candidates$path, candidates$duplicate_of)
    scan <- prune_inventory(audit, paths, workers, verbose)
    files <- scan$files
    current <- scan$archives
    matched <- current[match(candidates$path, current$path), , drop = FALSE]
    eligible <- matched$temporary_duplicate &
      matched$duplicate_of == candidates$duplicate_of &
      matched$sha256 == candidates$sha256
    candidates$reason <- ifelse(
      matched$referenced %in% TRUE,
      "Now referenced by a saved record.",
      "The audited pair is missing, changed or no longer eligible."
    )
    rows <- which(eligible)
    revdep_progress(verbose, "Rechecking %d eligible pairs.", length(rows))
    from <- match(candidates$path, files$path)
    keep <- match(candidates$duplicate_of, files$path)
    for (i in rows) {
      pair <- files[c(from[i], keep[i]), , drop = FALSE]
      result <- prune_archive_pair(pair, dry_run)
      candidates$status[i] <- result$status
      candidates$reason[i] <- result$reason
    }
  }
  prune_report(candidates, dry_run)
}

check_prune_request <- function(audit, dry_run) {
  if (!is.logical(dry_run) || length(dry_run) != 1L || is.na(dry_run)) {
    stop("`dry_run` must be TRUE or FALSE.", call. = FALSE)
  }
  require_supported_revdep_runner()
  if (!inherits(audit, "revdep_cache_audit")) {
    stop("`audit` must be a revdep_cache_audit() result.", call. = FALSE)
  }
  check_prune_records(audit$records)
}

prune_inventory <- function(audit, paths, workers, verbose) {
  roots <- attr(audit, "roots", exact = TRUE)
  if (is.null(roots)) {
    roots <- unique(audit$storage$root)
  }
  if (!identical(normalizePath(roots, mustWork = TRUE), roots)) {
    stop("An audited directory has moved or become a link.", call. = FALSE)
  }
  files <- audit_files(roots, verbose)
  saved <- audit_records(files$path, audit$records$path)
  check_prune_records(saved$records)
  # Limit inspection to the original pairs, even if new copies exist.
  files <- files[files$path %in% paths, , drop = FALSE]
  current <- audit_duplicates(audit_archives(files, workers, verbose), saved)
  list(files = files, archives = current)
}

check_prune_records <- function(records) {
  failed <- which(is.na(records$format))
  if (length(failed)) {
    stop(
      "Cannot prune with unreadable records: ",
      records$path[failed[1L]],
      call. = FALSE
    )
  }
}

prune_files_unchanged <- function(files) {
  # Inspection of a large set can take minutes, even with several workers.
  identical(normalizePath(files$path, mustWork = FALSE), files$path) &&
    isTRUE(all(!audit_files_changed(files)))
}

prune_archive_pair <- function(pair, dry_run) {
  if (!prune_files_unchanged(pair)) {
    return(list(status = "skipped", reason = "File changed since inspection."))
  }
  if (dry_run) {
    return(list(status = "would_remove", reason = NA_character_))
  }
  # file.remove() operates on one literal path, without glob expansion.
  removed <- tryCatch(
    file.remove(pair$path[1L]),
    warning = identity,
    error = identity
  )
  if (isTRUE(removed)) {
    return(list(status = "removed", reason = NA_character_))
  }
  reason <- if (inherits(removed, "condition")) {
    conditionMessage(removed)
  } else {
    "Could not remove file."
  }
  list(status = "failed", reason = reason)
}

prune_report <- function(files, dry_run) {
  preview <- files$status == "would_remove"
  removed <- files$status == "removed"
  summary <- data.frame(
    dry_run = dry_run,
    candidates = nrow(files),
    would_remove = sum(preview),
    would_remove_bytes = sum(files$allocated_bytes[preview]),
    removed = sum(removed),
    removed_bytes = sum(files$allocated_bytes[removed]),
    skipped = sum(files$status == "skipped"),
    failed = sum(files$status == "failed")
  )
  structure(
    list(summary = summary, files = files),
    class = "revdep_cache_prune"
  )
}

#' @export
print.revdep_cache_prune <- function(x, ...) {
  s <- x$summary
  kind <- if (is.null(s$repositories)) "temporary" else "source"
  if (s$dry_run) {
    cat(sprintf(
      "Dry run: would remove %d %s archives (%.2f GiB).\n",
      s$would_remove,
      kind,
      s$would_remove_bytes / 1024^3
    ))
  } else {
    cat(sprintf(
      "Removed %d %s archives (%.2f GiB).\n",
      s$removed,
      kind,
      s$removed_bytes / 1024^3
    ))
  }
  if (!is.null(s$repositories)) {
    cat(sprintf("Source repositories: %d.\n", s$repositories))
  }
  cat(sprintf("Skipped: %d. Failed: %d.\n", s$skipped, s$failed))
  invisible(x)
}
