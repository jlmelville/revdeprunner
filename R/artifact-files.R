validate_package_archive_name <- function(archive_name) {
  if (
    !is.character(archive_name) ||
      length(archive_name) != 1L ||
      is.na(archive_name) ||
      !nzchar(archive_name) ||
      !identical(archive_name, basename(archive_name))
  ) {
    stop("`archive_name` must be one archive basename.", call. = FALSE)
  }
  package_archive_suffix(archive_name)
  archive_name
}

normalize_artifact_path <- function(path, path_plan) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path)
  ) {
    stop("`path` must be one non-empty path.", call. = FALSE)
  }

  path <- path.expand(path)
  if (!runtime_path_is_absolute(path) || grepl("\\\\", path)) {
    stop("`path` must be an absolute forward-slash path.", call. = FALSE)
  }
  if (path_is_link(path)) {
    stop("The artifact path must not be a symbolic link.", call. = FALSE)
  }
  if (!file.exists(path)) {
    stop("The artifact path must identify an existing file.", call. = FALSE)
  }

  resolved <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (!identical(path, resolved)) {
    stop("`path` must be a resolved physical path.", call. = FALSE)
  }
  if (!utils::file_test("-f", resolved) || dir.exists(resolved)) {
    stop("The artifact path must identify a regular file.", call. = FALSE)
  }
  if (file.access(resolved, mode = 4L) != 0L) {
    stop("The artifact path must be readable.", call. = FALSE)
  }

  approved_roots <- c(
    path_plan$source_cache_roots,
    runtime_role_path(path_plan, "run"),
    file.path(runtime_role_path(path_plan, "binary-cache"), "src", "contrib"),
    file.path(runtime_role_path(path_plan, "binary-cache"), "artifacts"),
    file.path(runtime_role_path(path_plan, "source-cache"), "artifacts"),
    file.path(runtime_role_path(path_plan, "source-cache"), "src", "contrib")
  )
  contained <- vapply(
    approved_roots,
    path_is_within,
    logical(1L),
    path = resolved
  )
  if (!any(contained)) {
    stop("The artifact must remain within a cache or run root.", call. = FALSE)
  }

  resolved
}

artifact_file_snapshot <- function(path) {
  info <- file.info(path, extra_cols = FALSE)
  if (
    nrow(info) != 1L ||
      is.na(info$isdir) ||
      info$isdir ||
      is.na(info$size) ||
      is.na(info$mtime) ||
      is.na(info$mode)
  ) {
    stop("Unable to observe the complete artifact file.", call. = FALSE)
  }

  list(
    size_bytes = unname(info$size),
    modified_at = unname(as.numeric(info$mtime)),
    mode = unname(as.character(info$mode)),
    sha256 = digest::digest(
      path,
      algo = "sha256",
      file = TRUE,
      serialize = FALSE
    )
  )
}

validate_artifact_file_unchanged <- function(path, before) {
  after <- artifact_file_snapshot(path)
  if (!identical(after, before)) {
    stop("The artifact file changed while it was in use.", call. = FALSE)
  }

  invisible(after)
}

validate_package_archive <- function(
  path,
  artifact,
  archive_name = basename(path)
) {
  observed_sha256 <- digest::digest(
    path,
    algo = "sha256",
    file = TRUE,
    serialize = FALSE
  )
  if (!identical(observed_sha256, artifact$sha256)) {
    stop("Artifact payload does not match its SHA-256 identity.", call. = FALSE)
  }

  metadata <- read_archive_metadata(
    path,
    archive_filename_fields(archive_name),
    archive_name
  )
  if (!identical(metadata$status, "ok")) {
    stop(
      sprintf("Artifact archive validation failed: %s", metadata$error),
      call. = FALSE
    )
  }
  observed <- c(
    package = metadata$package,
    version = metadata$version,
    archive_type = metadata$archive_type
  )
  expected <- unlist(
    artifact[c("package", "version", "archive_type")],
    use.names = TRUE
  )
  if (!identical(observed, expected)) {
    stop(
      "Artifact archive metadata does not match its identity.",
      call. = FALSE
    )
  }

  invisible(metadata)
}

package_archive_suffix <- function(path) {
  matched <- regexpr(
    "\\.(?:tar\\.(?:gz|bz2|xz)|tgz|zip)$",
    basename(path),
    ignore.case = TRUE,
    perl = TRUE
  )
  if (matched[[1L]] == -1L) {
    stop("Package archive has an unsupported suffix.", call. = FALSE)
  }

  substring(basename(path), matched)
}

path_is_link <- function(path) {
  target <- Sys.readlink(path)
  length(target) == 1L && !is.na(target) && nzchar(target)
}

normalize_regular_artifact_file <- function(path, label) {
  path <- validate_contract_text(path, label)
  expanded <- path.expand(path)
  if (
    path_is_link(expanded) ||
      !utils::file_test("-f", expanded) ||
      dir.exists(expanded)
  ) {
    stop(
      sprintf("The %s must be a regular non-link file.", label),
      call. = FALSE
    )
  }
  normalizePath(expanded, winslash = "/", mustWork = TRUE)
}

pin_cache_artifact <- function(source_path, path, artifact, archive_name) {
  ensure_revdep_directory(dirname(path), "immutable archive storage")
  if (!file.exists(path)) {
    staged <- tempfile(
      ".artifact-",
      tmpdir = dirname(path),
      fileext = package_archive_suffix(archive_name)
    )
    on.exit(unlink(staged, force = TRUE), add = TRUE)
    if (!file.copy(source_path, staged, copy.mode = FALSE, copy.date = FALSE)) {
      stop("Unable to stage an immutable archive.", call. = FALSE)
    }
    validate_package_archive(staged, artifact, archive_name)
    # Link publication is atomic and cannot overwrite a concurrently published file.
    if (!suppressWarnings(file.link(staged, path)) && !file.exists(path)) {
      stop("Unable to publish an immutable archive.", call. = FALSE)
    }
  }
  validate_package_archive(path, artifact, archive_name)
  normalizePath(path, winslash = "/", mustWork = TRUE)
}

# This flat repository is a discovery index. Keep its mutable files separate
# from the immutable archives referenced by saved preparations.
publish_cache_index <- function(pinned, artifact, contrib) {
  root <- ensure_revdep_directory(contrib, "runner cache")
  name <- basename(pinned)
  path <- file.path(root, name)
  current <- !path_is_link(path) &&
    utils::file_test("-f", path) &&
    identical(
      digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE),
      artifact$sha256
    )
  if (!current) {
    staged <- tempfile(
      ".archive-",
      tmpdir = root,
      fileext = package_archive_suffix(name)
    )
    on.exit(unlink(staged, force = TRUE), add = TRUE)
    if (!file.copy(pinned, staged, copy.mode = FALSE, copy.date = FALSE)) {
      stop("Unable to stage the runner cache archive.", call. = FALSE)
    }
    validate_package_archive(staged, artifact, name)
    if (!file.rename(staged, path)) {
      stop("Unable to publish the runner cache archive.", call. = FALSE)
    }
  }
  cranlike::add_PACKAGES(name, dir = root)
  pinned
}
