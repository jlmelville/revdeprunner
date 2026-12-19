#' Inspect cache storage and saved reverse-dependency work
#'
#' Measure disk use and find identical archives, older package versions and
#' workspace references. This read-only operation does not prepare packages,
#' take workspace locks, create missing directories or remove files.
#'
#' @param paths Directories to scan recursively. The default scans the existing
#'   data and run directories described in [revdep_prepare()] and the ordinary
#'   crancache if available. Explicit paths replace these defaults. Nested and
#'   repeated paths count once. Supply only trusted trees containing runner
#'   checkpoints. The audit reads matching RDS files under `checkpoints/`.
#' @param records Additional trusted RDS files containing saved plans,
#'   preparations, comparisons or checkpoints. The audit never follows paths
#'   from records to expand the scan.
#' @param repos Named source repository URLs as in [revdep_plan()]. By default
#'   compare versions offline against the newest observed version per package.
#'   Supply repositories to compare against the first offering each package.
#' @param workers Number of processes for hashing and reading archives. The
#'   default is sequential. Use multiple workers in a terminal R session on
#'   Linux or macOS with sufficient memory and disk bandwidth.
#' @param verbose Show progress messages.
#'
#' @return A `revdep_cache_audit` list with the following tables.
#' * `summary` gives totals. `duplicate_bytes` counts extra copies by SHA-256.
#'   `temporary_duplicate_bytes` is the subset in temporary directories with
#'   a readable non-temporary match and no observed file or directory reference.
#'   It is unknown if a record could not be read. These estimates overlap.
#' * `storage` counts regular files and allocated bytes by root and first
#'   subdirectory. Hard-linked files share one allocation. Directory blocks
#'   and symbolic links inside the roots are excluded.
#' * `archives` lists file paths, sizes, hashes, package metadata, inspection
#'   status and error, `duplicate_of`, `temporary`, `referenced`, and version
#'   comparisons (`reference_version`, `older`). `compatible` checks a binary's
#'   R major/minor and platform. `receipt_present` records whether a managed
#'   binary's receipt was found in the scan. Neither verifies build inputs.
#'   Unknown or inapplicable checks are `NA`.
#'   `temporary_duplicate` identifies the rows in the temporary estimate.
#' * `records` lists formats and read errors. `references` links each record
#'   to observed paths by kind (archive, provider, workspace, checkpoint).
#' * `workspaces` lists directories under the run root or a `runs` directory,
#'   their allocated bytes, newest file modification time and whether any
#'   inspected record names that workspace or a directory within it.
#'
#' @details Run on idle caches. Checking archive contents can take minutes.
#'   Inspection covers package-version filenames ending in .tar.gz, .tar.xz,
#'   .tar.bz2, .tgz or .zip, including pak's platform suffix. Other files
#'   count toward storage only. Temporary directories are `tmp`, `temp` or
#'   R session directories (`Rtmp...`) below a scan root. Archive references
#'   include files beneath recorded provider and workspace paths.
#'   A path can have a distinct role even when its contents are duplicated.
#'   For example, the repository index and a pinned binary can contain the
#'   same bytes. Old versions may support frozen plans. References are best
#'   effort, especially for historical formats. Missing references do not
#'   establish that a file or workspace can be discarded.
#'
#' @seealso [revdep_cache_prune()] for temporary duplicates and
#'   [revdep_cache_prune_sources()] for retired source repositories.
#' @examples
#' \dontrun{
#' audit <- revdep_cache_audit()
#' audit$storage
#' subset(audit$archives, temporary_duplicate)
#' subset(audit$workspaces, !referenced)
#' }
#' @export
revdep_cache_audit <- function(
  paths = NULL,
  records = character(),
  repos = NULL,
  workers = 1L,
  verbose = FALSE
) {
  verbose <- revdep_verbose(verbose)
  require_supported_revdep_runner()
  workers <- audit_workers(workers)
  if (!is.character(records) || anyNA(records) || any(!nzchar(records))) {
    stop("`records` must be a character vector of RDS paths.", call. = FALSE)
  }
  roots <- audit_roots(paths)
  records <- normalizePath(records, winslash = "/", mustWork = TRUE)
  versions <- if (!is.null(repos)) audit_repository_versions(repos)
  files <- audit_files(roots, verbose)
  saved <- audit_records(files$path, records)
  archives <- audit_archives(files, workers, verbose)
  # Keep empty roots in scope for checkpoints created after the audit.
  report <- audit_report(files, archives, saved, versions)
  attr(report, "roots") <- roots
  report
}

audit_workers <- function(workers) {
  if (
    !is.numeric(workers) ||
      is.complex(workers) ||
      length(workers) != 1L ||
      !is.finite(workers) ||
      workers < 1 ||
      workers > .Machine$integer.max ||
      workers != floor(workers)
  ) {
    stop("`workers` must be a positive whole number.", call. = FALSE)
  }
  as.integer(workers)
}

audit_repository_versions <- function(repos) {
  repos <- revdep_plan_repositories(repos)
  database <- revdep_plan_package_database(repos$bases)
  failed <- attr(database, "failed_indexes")
  if (length(failed)) {
    stop(
      "Unavailable audit indexes: ",
      paste(failed, collapse = ", "),
      call. = FALSE
    )
  }
  rows <- revdep_plan_canonical_rows(database, repos$contrib)$database
  stats::setNames(rows$Version, rows$Package)
}

audit_storage <- function(files) {
  relative <- substring(files$path, nchar(files$root) + 2L)
  directory <- sub("/.*$", "", relative)
  directory[!grepl("/", relative, fixed = TRUE)] <- "."
  path <- file.path(files$root, directory)
  groups <- split(seq_along(path), path)
  first <- vapply(groups, "[[", integer(1L), 1L)
  storage <- data.frame(
    root = files$root[first],
    directory = directory[first],
    files = lengths(groups),
    allocated_bytes = vapply(
      groups,
      function(i) sum(files$allocated_bytes[i]),
      numeric(1L)
    ),
    row.names = NULL
  )
  storage[order(-storage$allocated_bytes), , drop = FALSE]
}

audit_duplicates <- function(archives, saved) {
  refs <- saved$references
  valid <- archives$status == "ok"
  archives$referenced <- archives$path %in% refs$path
  for (path in unique(refs$path[refs$kind %in% c("provider", "workspace")])) {
    archives$referenced <- archives$referenced |
      startsWith(archives$path, paste0(path, "/"))
  }
  relative <- substring(archives$path, nchar(archives$root) + 2L)
  archives$temporary <- grepl("(^|/)(Rtmp[[:alnum:]]+|tmp|temp)/", relative)
  # Prefer a non-temporary, referenced original. Never count a hard link
  # as an independently reclaimable copy.
  priority <- order(
    !valid,
    archives$temporary,
    !archives$referenced,
    archives$links == 1L,
    archives$path,
    method = "radix"
  )
  first <- priority[match(archives$sha256, archives$sha256[priority])]
  extra <- !is.na(archives$sha256) &
    first != seq_along(first) &
    archives$links == 1L
  archives$duplicate_of <- archives$path[first]
  archives$duplicate_of[!extra] <- NA_character_
  archives$temporary_duplicate <- extra &
    archives$temporary &
    !archives$referenced &
    valid &
    valid[first] &
    !archives$temporary[first]
  if (anyNA(saved$records$format)) {
    archives$temporary_duplicate[] <- NA
  }
  archives
}

audit_report <- function(files, archives, saved, versions) {
  refs <- saved$references
  valid <- archives$status == "ok"
  binary <- valid & archives$archive_type == "binary"
  archives$compatible <- compatible_cache_binaries(
    archives,
    revdep_compatibility_lane()
  )
  archives$compatible[!binary] <- NA
  managed <- binary &
    grepl("/binary-cache/(src/contrib|artifacts)/", archives$path)
  data <- sub(
    "/binary-cache/(src/contrib|artifacts)/.*$",
    "",
    archives$path[managed]
  )
  archives$receipt_present <- rep(NA, nrow(archives))
  archives$receipt_present[managed] <- binary_receipt_path(
    data,
    archives$sha256[managed]
  ) %in%
    files$path

  basis <- if (is.null(versions)) "cache" else "repositories"
  version <- package_version(archives$version, strict = FALSE)
  if (is.null(versions)) {
    rows <- order(version, decreasing = TRUE, na.last = NA)
    rows <- rows[valid[rows]]
    versions <- stats::setNames(archives$version[rows], archives$package[rows])
  }
  archives$reference_version <- unname(versions[match(
    archives$package,
    names(versions)
  )])
  archives$older <- version <
    package_version(archives$reference_version, strict = FALSE)
  archives$older[!valid] <- NA

  archives <- audit_duplicates(archives, saved)
  summary <- data.frame(
    files = nrow(files),
    allocated_bytes = sum(files$allocated_bytes),
    archives = nrow(archives),
    duplicate_bytes = sum(archives$allocated_bytes[
      !is.na(archives$duplicate_of)
    ]),
    temporary_duplicate_bytes = if (anyNA(saved$records$format)) {
      NA_real_
    } else {
      sum(archives$allocated_bytes[archives$temporary_duplicate])
    },
    version_basis = basis,
    older = sum(archives$older, na.rm = TRUE),
    incompatible = sum(!archives$compatible, na.rm = TRUE),
    archive_errors = sum(!valid),
    record_errors = sum(!is.na(saved$records$error))
  )
  structure(
    list(
      summary = summary,
      storage = audit_storage(files),
      archives = archives,
      workspaces = audit_workspaces(files, refs),
      records = saved$records,
      references = refs
    ),
    class = "revdep_cache_audit"
  )
}

#' @export
print.revdep_cache_audit <- function(x, ...) {
  s <- x$summary
  cat(sprintf(
    "Cache audit: %.2f GiB in %d files, including %d archives.\n",
    s$allocated_bytes / 1024^3,
    s$files,
    s$archives
  ))
  cat(sprintf(
    "Extra archive copies: %.2f GiB. Temporary subset for review: %.2f GiB.\n",
    s$duplicate_bytes / 1024^3,
    s$temporary_duplicate_bytes / 1024^3
  ))
  cat(sprintf(
    "Older versions (%s): %d. Incompatible binaries: %d.\n",
    s$version_basis,
    s$older,
    s$incompatible
  ))
  cat(sprintf(
    "Inspection errors: %d archives, %d records.\n",
    s$archive_errors,
    s$record_errors
  ))
  invisible(x)
}
