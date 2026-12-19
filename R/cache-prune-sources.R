#' Preview or empty reviewed source repositories
#'
#' Retire complete CRAN or Bioconductor source repositories from an idle,
#' private crancache. Supply one reviewed pair for every source archive.
#' There is no automatic selection of repositories or replacement copies.
#'
#' @param audit A trusted [revdep_cache_audit()] result covering the private
#'   caches, retained copies and relevant saved work.
#' @param pairs A nonempty data frame with character columns `path` (archive
#'   to remove) and `duplicate_of` (archive to keep), using exact paths from
#'   `audit$archives`. A retained path can serve multiple copies. Choose it
#'   outside all selected repositories, even if the audit picked a different
#'   path as the first copy of that hash.
#' @param dry_run If `TRUE` (the default), leave the repositories unchanged.
#'   Set to `FALSE` to remove the reviewed sources and reset their indexes.
#' @inheritParams revdep_cache_audit
#'
#' @details Only select trusted, retired `R-crancache/cran/src/contrib` or
#'   `R-crancache/bioc/src/contrib` directories. Keep all caches idle. No
#'   locks are taken. External scripts and unsaved work can still depend on
#'   these exact paths. The current crancache is excluded when detected.
#'
#'   Both modes check all pairs against the audit and fresh SHA-256 hashes,
#'   reread saved records and check each repository against its four indexes.
#'   An incomplete selection, extra entry, reference to a selected archive
#'   or missing match stops the whole request before removal.
#'
#'   Removal replaces each directory with a checked empty repository before
#'   deleting the old files. The parent cache and binary repositories stay
#'   in place. A failure during removal can leave earlier repositories empty.
#'   Inspect any reported backup directory before retrying with a new audit.
#'
#' @return A `revdep_cache_prune` report as in [revdep_cache_prune()], with
#'   a count of `repositories` in `summary` and a `repository` column in
#'   `files`. Byte estimates include archives only.
#' @examples
#' \dontrun{
#' old <- "/path/to/retired/R-crancache/cran/src/contrib"
#' audit <- revdep_cache_audit(c(old, "/path/to/retained/cache"))
#' pairs <- subset(audit$archives, dirname(path) == old,
#'   select = c(path, duplicate_of)
#' )
#' # Review every retained path before continuing.
#' revdep_cache_prune_sources(audit, pairs)
#' }
#' @export
revdep_cache_prune_sources <- function(
  audit,
  pairs,
  dry_run = TRUE,
  workers = 1L,
  verbose = FALSE
) {
  workers <- audit_workers(workers)
  verbose <- revdep_verbose(verbose)
  check_prune_request(audit, dry_run)
  if (
    !is.data.frame(pairs) ||
      !nrow(pairs) ||
      !is.character(pairs[["path"]]) ||
      !is.character(pairs[["duplicate_of"]]) ||
      anyNA(pairs$path) ||
      anyNA(pairs$duplicate_of) ||
      anyDuplicated(pairs$path)
  ) {
    stop(
      "Supply unique source paths and retained copies in `pairs`.",
      call. = FALSE
    )
  }
  repos <- unique(dirname(pairs$path))
  active <- normalizePath(revdep_crancache_root(), mustWork = TRUE)
  if (
    !all(grepl("/R-crancache/(cran|bioc)/src/contrib$", repos)) ||
      any(dirname(dirname(dirname(repos))) %in% active) ||
      any(dirname(pairs$duplicate_of) %in% repos)
  ) {
    stop(
      "Select private source repositories and keep copies outside them.",
      call. = FALSE
    )
  }
  hashes <- audit$archives$sha256[match(pairs$path, audit$archives$path)]
  check_source_pairs(pairs, audit$archives, hashes)
  indexes <- unlist(lapply(repos, file.path, stock_cache_index_names()))
  paths <- c(pairs$path, pairs$duplicate_of, indexes)
  scan <- prune_inventory(audit, paths, workers, verbose)
  candidates <- check_source_pairs(pairs, scan$archives, hashes)
  candidates$repository <- dirname(candidates$path)
  candidates$duplicate_of <- pairs$duplicate_of
  groups <- split(candidates, candidates$repository)

  # Check every repository before changing the first one.
  for (repo in repos) {
    rows <- groups[[repo]]
    check_source_repository(repo, rows, scan$files)
    expected <- rows[
      order(rows$package, method = "radix"),
      c("package", "version", "path")
    ]
    names(expected)[3L] <- "archive_name"
    expected$archive_name <- basename(expected$archive_name)
    rownames(expected) <- NULL
    validate_stock_cache_indexes(repo, expected)
  }
  if (!dry_run) {
    for (repo in repos) {
      revdep_progress(verbose, "Emptying source repository %s.", repo)
      empty_source_repository(repo, groups[[repo]], scan$files)
    }
  }
  candidates$status <- if (dry_run) "would_remove" else "removed"
  candidates$reason <- NA_character_
  report <- prune_report(candidates, dry_run)
  report$summary$repositories <- length(repos)
  report
}

check_source_pairs <- function(pairs, archives, hashes) {
  selected <- dirname(archives$path) %in% dirname(pairs$path)
  if (!setequal(archives$path[selected], pairs$path)) {
    stop(
      "Select every audited archive in each source repository.",
      call. = FALSE
    )
  }
  from <- archives[match(pairs$path, archives$path), , drop = FALSE]
  keep <- archives[match(pairs$duplicate_of, archives$path), , drop = FALSE]
  valid <- from$status == "ok" &
    keep$status == "ok" &
    from$archive_type == "source" &
    keep$archive_type == "source" &
    !from$temporary &
    !keep$temporary &
    !from$referenced &
    from$links == 1L &
    keep$links == 1L &
    from$sha256 == hashes &
    keep$sha256 == hashes
  if (!isTRUE(all(valid))) {
    stop(
      "Missing, changed, referenced or ineligible source pair: ",
      from$path[which(!valid | is.na(valid))[1L]],
      call. = FALSE
    )
  }
  from[c("path", "package", "version", "sha256", "allocated_bytes")]
}

check_source_repository <- function(repo, rows, files) {
  entries <- list.files(repo, all.files = TRUE, no.. = TRUE)
  expected <- c(basename(rows$path), stock_cache_index_names())
  paths <- unique(c(file.path(repo, expected), rows$duplicate_of))
  info <- files[files$path %in% paths, , drop = FALSE]
  if (
    !setequal(entries, expected) ||
      nrow(info) != length(paths) ||
      any(info$links != 1L) ||
      !prune_files_unchanged(info)
  ) {
    stop(
      "Unexpected, linked or changed files in source repository: ",
      repo,
      call. = FALSE
    )
  }
}

empty_source_repository <- function(repo, rows, files) {
  empty <- tempfile(".empty-", tmpdir = dirname(repo))
  backup <- tempfile(".retired-", tmpdir = dirname(repo))
  if (!dir.create(empty, mode = file.mode(repo))) {
    stop("Cannot stage empty indexes for ", repo, call. = FALSE)
  }
  on.exit(unlink(empty, recursive = TRUE, expand = FALSE), add = TRUE)
  cranlike::create_empty_PACKAGES(empty)
  validate_stock_empty_contrib(empty)
  check_source_repository(repo, rows, files)

  # Keep the old indexes and payloads together until the replacement is ready.
  suspendInterrupts({
    if (!suppressWarnings(file.rename(repo, backup))) {
      stop("Cannot move source repository: ", repo, call. = FALSE)
    }
    if (!suppressWarnings(file.rename(empty, repo))) {
      if (!suppressWarnings(file.rename(backup, repo))) {
        stop("Restore source repository from ", backup, call. = FALSE)
      }
      stop("Could not install empty indexes. Restored ", repo, call. = FALSE)
    }
  })
  # Never recursively delete a cache tree, even after detaching it.
  entries <- c(basename(rows$path), stock_cache_index_names())
  removed <- suppressWarnings(file.remove(file.path(backup, entries)))
  if (!all(removed) || !suppressWarnings(file.remove(backup))) {
    stop("Inspect remaining files in ", backup, call. = FALSE)
  }
}
