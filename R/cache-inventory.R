audit_roots <- function(paths) {
  if (is.null(paths)) {
    paths <- c(unlist(revdep_storage_paths()), revdep_crancache_root())
    paths <- paths[dir.exists(paths)]
  }
  if (!is.character(paths) || anyNA(paths) || any(!nzchar(paths))) {
    stop("`paths` must be a character vector of directories.", call. = FALSE)
  }
  paths <- unique(vapply(paths, normalize_cache_root, character(1L)))
  # A parent already includes its descendants. Walk each tree only once.
  paths <- paths[order(nchar(paths), paths, method = "radix")]
  roots <- character()
  for (path in paths) {
    if (!any(vapply(roots, path_is_within, logical(1L), path = path))) {
      roots <- c(roots, path)
    }
  }
  roots
}

audit_files <- function(roots, verbose) {
  # Walk one level at a time. Recursive list.files follows directory
  # links and recursive fs::dir_info crashed on a large WSL workspace.
  files <- list()
  for (root in roots) {
    revdep_progress(verbose, "Counting files under %s.", root)
    pending <- root
    while (length(pending)) {
      denied <- file.access(pending, 5L) != 0L
      if (any(denied)) {
        stop(
          "Cannot read directory: ",
          pending[which(denied)[1L]],
          call. = FALSE
        )
      }
      paths <- list.files(
        pending,
        all.files = TRUE,
        full.names = TRUE,
        no.. = TRUE
      )
      info <- fs::file_info(paths)
      pending <- paths[info$type == "directory"]
      regular <- info$type == "file"
      files[[length(files) + 1L]] <- data.frame(
        root = rep.int(root, sum(regular)),
        path = paths[regular],
        size_bytes = as.numeric(info$size[regular]),
        allocated_bytes = info$blocks[regular] * 512,
        modified = info$modification_time[regular],
        changed = info$change_time[regular],
        links = info$hard_links[regular],
        device = info$device_id[regular],
        inode = info$inode[regular]
      )
    }
  }
  if (!length(files)) {
    return(data.frame(
      root = character(),
      path = character(),
      size_bytes = numeric(),
      allocated_bytes = numeric(),
      modified = as.POSIXct(character()),
      changed = as.POSIXct(character()),
      links = numeric(),
      device = numeric(),
      inode = numeric()
    ))
  }
  files <- do.call(rbind, files)
  # Keep every referenced name visible, charging the blocks only once.
  linked <- which(files$links > 1)
  aliases <- duplicated(files[linked, c("device", "inode")])
  files$allocated_bytes[linked[aliases]] <- 0
  files
}

audit_archive_names <- function(paths) {
  # pak appends a build platform to the full source filename.
  sub("([.]tar[.]gz)-.+$", "\\1", basename(paths))
}

audit_archives <- function(files, workers, verbose) {
  filenames <- audit_archive_names(files$path)
  # Mixed workspaces contain ordinary ZIP and tar files (e.g. test data).
  rows <- which(is_package_archive(filenames))
  versions <- vapply(
    filenames[rows],
    function(name) {
      archive_filename_fields(name)$version
    },
    character(1L),
    USE.NAMES = FALSE
  )
  rows <- rows[!is.na(package_version(versions, strict = FALSE))]
  archives <- files[rows, , drop = FALSE]
  filenames <- filenames[rows]
  revdep_progress(
    verbose,
    "Hashing %d archives (%.2f GiB).",
    length(rows),
    sum(archives$size_bytes) / 1024^3
  )
  inspect <- lapply
  if (workers > 1L && length(rows) > 1L) {
    # Forked workers can remain unreaped after processx runs a preparation.
    cluster <- parallel::makePSOCKcluster(
      min(workers, length(rows)),
      rscript_args = "--vanilla"
    )
    on.exit(parallel::stopCluster(cluster), add = TRUE)
    # Use the same package as the caller, including in a load_all() session.
    dev <- isNamespaceLoaded("pkgload") &&
      pkgload::is_dev_package("revdeprunner")
    setup <- bquote({
      .libPaths(.(.libPaths()))
      if (.(dev)) {
        pkgload::load_all(
          .(system.file(package = "revdeprunner")),
          helpers = FALSE,
          quiet = TRUE
        )
      }
      NULL
    })
    parallel::clusterCall(cluster, eval, setup)
    inspect <- function(paths, fun) {
      parallel::parLapplyLB(cluster, paths, fun, chunk.size = 32L)
    }
  }
  hashes <- inspect(archives$path, audit_archive_hash)
  archives$sha256 <- vapply(hashes, identity, character(1L))

  # Identical bytes can have different names. Validate the name as well.
  keys <- paste(archives$sha256, filenames)
  first <- which(!duplicated(keys))
  revdep_progress(verbose, "Checking %d distinct archives.", length(first))
  metadata <- inspect(archives$path[first], audit_archive_metadata)
  index <- match(keys, keys[first])
  for (field in c(
    "package",
    "version",
    "archive_type",
    "built",
    "platform",
    "status",
    "error"
  )) {
    archives[[field]] <- vapply(metadata, "[[", character(1L), field)[index]
  }
  changed <- audit_files_changed(archives)
  failed <- changed | is.na(archives$sha256)
  archives$sha256[failed] <- NA_character_
  archives$status[failed] <- "unreadable_file"
  archives$error[failed] <- "File changed or could not be hashed."
  archives$changed <- archives$device <- archives$inode <- NULL
  rownames(archives) <- NULL
  archives
}

audit_archive_hash <- function(path) {
  tryCatch(
    digest::digest(file = path, algo = "sha256"),
    error = function(e) NA_character_
  )
}

audit_archive_metadata <- function(path) {
  name <- audit_archive_names(path)
  read_archive_metadata(path, archive_filename_fields(name), name)
}

audit_files_changed <- function(files) {
  after <- fs::file_info(files$path, fail = FALSE)
  is.na(after$type) |
    after$type != "file" |
    after$modification_time != files$modified |
    after$change_time != files$changed |
    as.numeric(after$size) != files$size_bytes |
    after$inode != files$inode |
    after$device_id != files$device |
    after$hard_links != files$links
}
