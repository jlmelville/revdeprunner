checkout_identity <- function(path, package) {
  manifest <- snapshot_directory(path)
  description <- file.path(path, "DESCRIPTION")
  if (!utils::file_test("-f", description)) {
    stop("Copied package checkout has no DESCRIPTION.", call. = FALSE)
  }
  record <- read.dcf(description)
  if (
    nrow(record) != 1L ||
      !all(c("Package", "Version") %in% colnames(record)) ||
      !identical(unname(record[1L, "Package"]), package)
  ) {
    stop("Copied package checkout identity is inconsistent.", call. = FALSE)
  }
  list(
    package = package,
    version = validate_package_version(unname(record[1L, "Version"])),
    description_sha256 = digest::digest(
      description,
      algo = "sha256",
      file = TRUE,
      serialize = FALSE
    ),
    manifest = manifest
  )
}

checkout_entries <- function(root, top = TRUE) {
  entries <- list.files(root, all.files = TRUE, full.names = TRUE, no.. = TRUE)
  if (top) {
    entries <- entries[
      !basename(entries) %in% c(".git", ".Rproj.user", "revdep")
    ]
  }
  if (any(vapply(entries, path_is_link, logical(1L)))) {
    stop("Snapshot roots must not contain symbolic links.", call. = FALSE)
  }
  entries
}

snapshot_directory <- function(root) {
  root <- normalize_runtime_anchor(root, "snapshot root")
  files <- function(directory, top = FALSE) {
    entries <- checkout_entries(directory, top)
    directories <- dir.exists(entries)
    c(
      entries[!directories],
      unlist(lapply(entries[directories], files), use.names = FALSE)
    )
  }
  paths <- files(root, TRUE)
  if (length(paths) == 0L) {
    return(data.frame(
      relative_path = character(),
      size_bytes = numeric(),
      executable = logical(),
      sha256 = character(),
      stringsAsFactors = FALSE
    ))
  }
  info <- file.info(paths, extra_cols = FALSE)
  if (anyNA(info$isdir) || any(info$isdir)) {
    stop("Snapshot roots contain an unreadable entry.", call. = FALSE)
  }
  relative <- substring(paths, nchar(sub("/$", "", root)) + 2L)
  snapshot <- data.frame(
    relative_path = relative,
    size_bytes = unname(info$size),
    # A private umask can drop group and other bits on a faithful copy.
    executable = unname(file.access(paths, mode = 1L) == 0L),
    sha256 = vapply(
      paths,
      function(path) {
        digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE)
      },
      character(1L)
    ),
    stringsAsFactors = FALSE
  )
  snapshot <- snapshot[
    order(snapshot$relative_path, method = "radix"),
    ,
    drop = FALSE
  ]
  rownames(snapshot) <- NULL
  snapshot
}
