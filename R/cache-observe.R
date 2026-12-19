observe_cache_roots <- function(cache_roots, requests) {
  requests <- normalize_binary_reuse_requests(requests)
  requested <- package_version_key(requests$package, requests$version)
  observations <- lapply(seq_along(cache_roots), function(priority) {
    rows <- observe_cache_artifacts(cache_roots[[priority]], requested)
    rows$priority <- rep.int(as.integer(priority), nrow(rows))
    rows
  })
  observations <- Filter(function(rows) nrow(rows) > 0L, observations)
  if (length(observations) == 0L) {
    return(empty_cache_observations())
  }

  result <- do.call(rbind, observations)
  rownames(result) <- NULL
  result
}

observe_cache_artifacts <- function(cache_root, requested = NULL) {
  cache_root <- normalize_cache_root(cache_root)
  if (
    !is.null(requested) &&
      (!is.character(requested) || anyNA(requested))
  ) {
    stop(
      "`requested` must contain package/version keys or be `NULL`.",
      call. = FALSE
    )
  }
  paths <- walk_cache_files(cache_root)

  relative_paths <- cache_relative_path(cache_root, paths)
  ordering <- order(relative_paths, method = "radix")
  paths <- paths[ordering]
  relative_paths <- relative_paths[ordering]

  artifact <- which(
    !startsWith(relative_paths, "_meta/") &
      is_package_archive(relative_paths)
  )
  if (!is.null(requested)) {
    fields <- lapply(basename(paths[artifact]), archive_filename_fields)
    keys <- package_version_key(
      vapply(fields, `[[`, character(1L), "package"),
      vapply(fields, `[[`, character(1L), "version")
    )
    artifact <- artifact[keys %in% requested]
  }

  observe_artifacts(
    cache_root,
    paths[artifact],
    relative_paths[artifact]
  )
}

package_version_key <- function(package, version) {
  paste(package, version, sep = "\034")
}

normalize_binary_reuse_requests <- function(requests) {
  fields <- c("package", "version")
  if (
    !is.data.frame(requests) ||
      !identical(names(requests), fields) ||
      !all(vapply(requests, is.character, logical(1L))) ||
      nrow(requests) == 0L ||
      anyNA(requests)
  ) {
    stop("`requests` has an invalid structure.", call. = FALSE)
  }

  normalized <- data.frame(
    package = vapply(requests$package, validate_package_name, character(1L)),
    version = vapply(
      requests$version,
      validate_package_version,
      character(1L)
    ),
    stringsAsFactors = FALSE
  )
  if (anyDuplicated(normalized$package)) {
    stop("Binary reuse requests must contain unique packages.", call. = FALSE)
  }
  normalized <- normalized[
    order(normalized$package, normalized$version, method = "radix"),
    ,
    drop = FALSE
  ]
  rownames(normalized) <- NULL
  normalized
}

built_r_major_minor <- function(built) {
  result <- rep(NA_character_, length(built))
  present <- !is.na(built)
  matches <- regexec(
    "^R[[:space:]]+([0-9]+\\.[0-9]+)(?:\\.|;|$)",
    built[present]
  )
  fields <- regmatches(built[present], matches)
  result[present] <- vapply(
    fields,
    function(field) if (length(field) == 2L) field[[2L]] else NA_character_,
    character(1L)
  )
  result
}

walk_cache_files <- function(cache_root) {
  pending <- cache_root
  files <- character()

  while (length(pending) > 0L) {
    directory <- pending[[1L]]
    pending <- pending[-1L]

    if (file.access(directory, mode = 4L) != 0L) {
      stop(
        sprintf(
          "Cache traversal cannot read directory: %s",
          cache_relative_path(cache_root, directory)
        ),
        call. = FALSE
      )
    }

    entries <- tryCatch(
      list.files(
        directory,
        all.files = TRUE,
        full.names = TRUE,
        recursive = FALSE,
        include.dirs = TRUE,
        no.. = TRUE
      ),
      error = function(error) {
        stop("Cache directory traversal failed.", call. = FALSE)
      },
      warning = function(warning) {
        stop("Cache directory traversal failed.", call. = FALSE)
      }
    )
    if (length(entries) == 0L) {
      next
    }

    info <- file.info(entries, extra_cols = FALSE)
    links <- nzchar(Sys.readlink(entries))
    if (any(is.na(info$isdir))) {
      stop("Cache traversal encountered an unreadable entry.", call. = FALSE)
    }
    if (any(links & info$isdir)) {
      stop(
        "Cache traversal refuses symbolic-link directories.",
        call. = FALSE
      )
    }

    pending <- c(pending, entries[info$isdir])
    files <- c(files, entries[!info$isdir])
  }

  sort(files, method = "radix")
}

normalize_cache_root <- function(cache_root) {
  if (
    length(cache_root) != 1L ||
      is.na(cache_root) ||
      !is.character(cache_root) ||
      !nzchar(cache_root)
  ) {
    stop("`cache_root` must be one non-empty path.", call. = FALSE)
  }

  cache_root <- path.expand(cache_root)
  if (!file.exists(cache_root)) {
    stop("`cache_root` must identify an existing directory.", call. = FALSE)
  }

  cache_root <- normalizePath(
    cache_root,
    winslash = "/",
    mustWork = TRUE
  )

  if (!dir.exists(cache_root)) {
    stop("`cache_root` must identify a directory.", call. = FALSE)
  }

  cache_root
}

cache_relative_path <- function(cache_root, paths) {
  if (length(paths) == 0L) {
    return(character())
  }

  substring(paths, nchar(cache_root) + 2L)
}

is_package_archive <- function(paths) {
  grepl("\\.(?:tar\\.(?:gz|bz2|xz)|tgz|zip)$", paths, ignore.case = TRUE)
}

observe_artifacts <- function(cache_root, paths, relative_paths) {
  if (length(paths) == 0L) {
    return(empty_artifact_observations())
  }

  observations <- Map(
    observe_artifact,
    path = paths,
    relative_path = relative_paths,
    MoreArgs = list(cache_root = cache_root)
  )
  do.call(rbind, observations)
}

observe_artifact <- function(path, relative_path, cache_root) {
  facts <- observe_file(cache_root, path, relative_path)
  filename_fields <- archive_filename_fields(facts$filename)

  metadata <- list(
    package = filename_fields$package,
    version = filename_fields$version,
    built = NA_character_,
    platform = filename_fields$platform,
    needs_compilation = NA,
    archive_type = "unknown",
    status = facts$status,
    error = facts$error
  )

  if (identical(facts$status, "ok")) {
    metadata <- read_archive_metadata(path, filename_fields)
  }

  data.frame(
    cache_root = facts$cache_root,
    relative_path = facts$relative_path,
    filename = facts$filename,
    size_bytes = facts$size_bytes,
    modified_at = facts$modified_at,
    sha256 = facts$sha256,
    archive_type = metadata$archive_type,
    package = metadata$package,
    version = metadata$version,
    built = metadata$built,
    platform = metadata$platform,
    needs_compilation = metadata$needs_compilation,
    status = metadata$status,
    error = metadata$error,
    stringsAsFactors = FALSE
  )
}

observe_file <- function(cache_root, path, relative_path) {
  record <- list(
    cache_root = cache_root,
    relative_path = relative_path,
    filename = basename(path),
    size_bytes = NA_real_,
    modified_at = NA_character_,
    sha256 = NA_character_,
    status = "ok",
    error = NA_character_
  )

  resolved_path <- tryCatch(
    normalizePath(path, winslash = "/", mustWork = TRUE),
    error = function(error) NA_character_,
    warning = function(warning) NA_character_
  )
  if (is.na(resolved_path) || !path_is_within(cache_root, resolved_path)) {
    record$status <- "unreadable_file"
    record$error <- "File does not resolve within the cache root."
    return(record)
  }

  info <- file.info(path, extra_cols = FALSE)
  if (is.na(info$isdir) || info$isdir) {
    record$status <- "unreadable_file"
    record$error <- "File metadata is unavailable or does not describe a file."
    return(record)
  }

  record$size_bytes <- unname(info$size)
  record$modified_at <- format(
    info$mtime,
    format = "%Y-%m-%dT%H:%M:%OS6Z",
    tz = "UTC"
  )
  record$sha256 <- tryCatch(
    digest::digest(path, algo = "sha256", file = TRUE, serialize = FALSE),
    error = function(error) NA_character_,
    warning = function(warning) NA_character_
  )

  if (is.na(record$sha256)) {
    record$status <- "unreadable_file"
    record$error <- "Unable to calculate SHA-256."
  }

  record
}

archive_filename_fields <- function(filename) {
  stem <- sub(
    "\\.(?:tar\\.(?:gz|bz2|xz)|tgz|zip)$",
    "",
    filename,
    ignore.case = TRUE
  )
  binary_match <- regexec("^([^_]+)_([^_]+)_R_(.+)$", stem)
  binary_fields <- regmatches(stem, binary_match)[[1L]]

  if (length(binary_fields) == 4L) {
    return(list(
      package = binary_fields[[2L]],
      version = binary_fields[[3L]],
      platform = binary_fields[[4L]]
    ))
  }

  source_match <- regexec("^([^_]+)_([^_]+)$", stem)
  source_fields <- regmatches(stem, source_match)[[1L]]
  if (length(source_fields) == 3L) {
    return(list(
      package = source_fields[[2L]],
      version = source_fields[[3L]],
      platform = NA_character_
    ))
  }

  list(
    package = NA_character_,
    version = NA_character_,
    platform = NA_character_
  )
}

read_archive_metadata <- function(
  path,
  filename_fields,
  archive_name = path
) {
  tryCatch(
    {
      description <- read_archive_description(path, archive_name)
      package <- dcf_field(description, "Package")
      version <- dcf_field(description, "Version")
      built <- dcf_field(description, "Built")
      needs_compilation_field <- dcf_field(description, "NeedsCompilation")
      needs_compilation <- parse_needs_compilation(needs_compilation_field)
      platform <- built_platform(built)

      errors <- character()
      if (is.na(package) || !nzchar(package)) {
        errors <- c(errors, "DESCRIPTION has no Package field.")
      }
      if (is.na(version) || !nzchar(version)) {
        errors <- c(errors, "DESCRIPTION has no Version field.")
      }
      if (!is.na(needs_compilation_field) && is.na(needs_compilation)) {
        errors <- c(
          errors,
          "DESCRIPTION has an invalid NeedsCompilation field."
        )
      }
      explicit_binary_platform <- !is.na(filename_fields$platform)
      # Pure-R macOS binaries can omit the Built platform. Observation does not
      # attribute them to this host; selection still requires a platform.
      if (
        !is.na(built) &&
          is.na(platform) &&
          !explicit_binary_platform &&
          !identical(needs_compilation, FALSE)
      ) {
        errors <- c(errors, "DESCRIPTION has a Built field without a platform.")
      }
      if (
        !is.na(platform) &&
          explicit_binary_platform &&
          !identical(platform, filename_fields$platform)
      ) {
        errors <- c(errors, "Built platform does not match the filename.")
      }
      if (
        !is.na(package) &&
          !is.na(filename_fields$package) &&
          !identical(package, filename_fields$package)
      ) {
        errors <- c(errors, "Package field does not match the filename.")
      }
      if (
        !is.na(version) &&
          !is.na(filename_fields$version) &&
          !identical(version, filename_fields$version)
      ) {
        errors <- c(errors, "Version field does not match the filename.")
      }

      list(
        package = value_or_fallback(package, filename_fields$package),
        version = value_or_fallback(version, filename_fields$version),
        built = built,
        platform = value_or_fallback(platform, filename_fields$platform),
        needs_compilation = needs_compilation,
        archive_type = if (is.na(built)) "source" else "binary",
        status = if (length(errors) == 0L) "ok" else "incomplete_metadata",
        error = if (length(errors) == 0L) {
          NA_character_
        } else {
          paste(errors, collapse = " ")
        }
      )
    },
    error = function(error) {
      list(
        package = filename_fields$package,
        version = filename_fields$version,
        built = NA_character_,
        platform = filename_fields$platform,
        needs_compilation = NA,
        archive_type = "unknown",
        status = "unreadable_archive",
        error = conditionMessage(error)
      )
    }
  )
}

read_archive_description <- function(path, archive_name = path) {
  description_payload <- if (
    grepl("\\.zip$", archive_name, ignore.case = TRUE)
  ) {
    read_zip_description(path)
  } else {
    read_tar_description(path, archive_name)
  }
  description_connection <- rawConnection(description_payload, open = "r")
  on.exit(close(description_connection), add = TRUE)

  description <- tryCatch(
    read.dcf(description_connection),
    error = function(error) {
      stop("Unable to parse the package DESCRIPTION.", call. = FALSE)
    },
    warning = function(warning) {
      stop("Unable to parse the package DESCRIPTION.", call. = FALSE)
    }
  )
  if (nrow(description) != 1L) {
    stop("Package DESCRIPTION must contain exactly one record.", call. = FALSE)
  }

  description
}

read_zip_description <- function(path) {
  listing <- tryCatch(
    utils::unzip(path, list = TRUE),
    error = function(error) {
      stop("Unable to list ZIP archive contents.", call. = FALSE)
    },
    warning = function(warning) {
      stop("Unable to list ZIP archive contents.", call. = FALSE)
    }
  )
  member <- description_archive_member(listing$Name)
  member_size <- listing$Length[match(member, listing$Name)]
  validate_description_size(member_size)

  connection <- tryCatch(
    unz(path, member, open = "rb"),
    error = function(error) {
      stop("Unable to open ZIP package DESCRIPTION.", call. = FALSE)
    }
  )
  on.exit(close(connection), add = TRUE)
  read_exact_raw(connection, member_size, "ZIP package DESCRIPTION")
}

read_tar_description <- function(path, archive_name = path) {
  connection <- open_tar_connection(path, archive_name)
  on.exit(close(connection), add = TRUE)
  description <- NULL

  repeat {
    header <- readBin(connection, what = "raw", n = 512L)
    if (length(header) == 0L || all(header == as.raw(0L))) {
      break
    }
    if (length(header) != 512L) {
      stop("Tar archive has a truncated header.", call. = FALSE)
    }
    validate_tar_checksum(header)

    member <- tar_member_name(header)
    member_size <- tar_octal_field(header, 125L, 12L, "member size")
    type_flag <- tar_text_field(header, 157L, 1L)
    is_description <- is_description_archive_member(member)
    padded_size <- ceiling(member_size / 512) * 512

    if (is_description) {
      if (!type_flag %in% c("", "0")) {
        stop("Package DESCRIPTION must be a regular tar member.", call. = FALSE)
      }
      if (!is.null(description)) {
        stop(
          "Archive must contain exactly one top-level package DESCRIPTION.",
          call. = FALSE
        )
      }
      validate_description_size(member_size)
      description <- read_exact_raw(
        connection,
        member_size,
        "tar package DESCRIPTION"
      )
      skip_exact_raw(connection, padded_size - member_size)
    } else if (type_flag != "2") {
      # Symlinks have no payload, even when writers record the target's size.
      skip_exact_raw(connection, padded_size)
    }
  }

  if (is.null(description)) {
    stop(
      "Archive must contain exactly one top-level package DESCRIPTION.",
      call. = FALSE
    )
  }

  description
}

open_tar_connection <- function(path, archive_name = path) {
  if (grepl("\\.(?:tar\\.gz|tgz)$", archive_name, ignore.case = TRUE)) {
    return(gzfile(path, open = "rb"))
  }
  if (grepl("\\.tar\\.bz2$", archive_name, ignore.case = TRUE)) {
    return(bzfile(path, open = "rb"))
  }
  if (grepl("\\.tar\\.xz$", archive_name, ignore.case = TRUE)) {
    return(xzfile(path, open = "rb"))
  }

  stop("Unsupported tar compression format.", call. = FALSE)
}

tar_member_name <- function(header) {
  name <- tar_text_field(header, 1L, 100L)
  prefix <- tar_text_field(header, 346L, 155L)
  if (nzchar(prefix)) paste(prefix, name, sep = "/") else name
}

tar_text_field <- function(header, start, length) {
  field <- header[seq.int(start, length.out = length)]
  terminator <- match(as.raw(0L), field, nomatch = length(field) + 1L)
  field <- field[seq_len(terminator - 1L)]
  if (length(field) == 0L) "" else rawToChar(field)
}

tar_octal_field <- function(header, start, length, label) {
  field <- header[seq.int(start, length.out = length)]
  if (bitwAnd(as.integer(field[[1L]]), 128L) != 0L) {
    stop(
      sprintf("Tar %s uses an unsupported binary encoding.", label),
      call. = FALSE
    )
  }

  value <- trimws(tar_text_field(header, start, length))
  if (!nzchar(value)) {
    return(0)
  }
  if (!grepl("^[0-7]+$", value)) {
    stop(sprintf("Tar %s is not a valid octal value.", label), call. = FALSE)
  }

  digits <- as.integer(strsplit(value, "", fixed = TRUE)[[1L]])
  Reduce(function(total, digit) total * 8 + digit, digits, init = 0)
}

validate_tar_checksum <- function(header) {
  expected <- tar_octal_field(header, 149L, 8L, "header checksum")
  checksum_header <- header
  checksum_header[149L:156L] <- as.raw(32L)
  observed <- sum(as.integer(checksum_header))
  if (observed != expected) {
    stop("Tar archive has an invalid header checksum.", call. = FALSE)
  }

  invisible(NULL)
}

validate_description_size <- function(size) {
  if (length(size) != 1L || is.na(size) || size < 1 || size > 1024^2) {
    stop("Package DESCRIPTION has an invalid size.", call. = FALSE)
  }

  invisible(NULL)
}

read_exact_raw <- function(connection, size, label) {
  bytes <- readBin(connection, what = "raw", n = as.integer(size))
  if (length(bytes) != size) {
    stop(sprintf("Unable to read complete %s.", label), call. = FALSE)
  }

  bytes
}

skip_exact_raw <- function(connection, size) {
  remaining <- size
  while (remaining > 0) {
    chunk_size <- as.integer(min(remaining, 1024^2))
    chunk <- readBin(connection, what = "raw", n = chunk_size)
    if (length(chunk) != chunk_size) {
      stop("Tar archive is truncated.", call. = FALSE)
    }
    remaining <- remaining - chunk_size
  }

  invisible(NULL)
}

description_archive_member <- function(members) {
  safe_description <- is_description_archive_member(members)

  if (sum(safe_description) != 1L) {
    stop(
      "Archive must contain exactly one top-level package DESCRIPTION.",
      call. = FALSE
    )
  }

  members[[which(safe_description)]]
}

is_description_archive_member <- function(members) {
  normalized_members <- gsub("\\\\", "/", members)
  normalized_members <- sub("^(?:\\./)+", "", normalized_members)
  grepl("^[A-Za-z][A-Za-z0-9.]*/DESCRIPTION$", normalized_members)
}

dcf_field <- function(description, field) {
  if (!field %in% colnames(description)) {
    return(NA_character_)
  }

  value <- unname(trimws(description[1L, field]))
  if (is.na(value) || !nzchar(value)) NA_character_ else value
}

parse_needs_compilation <- function(value) {
  if (is.na(value)) {
    return(NA)
  }

  switch(
    tolower(value),
    yes = TRUE,
    no = FALSE,
    NA
  )
}

built_platform <- function(built) {
  if (is.na(built)) {
    return(NA_character_)
  }

  fields <- trimws(strsplit(built, ";", fixed = TRUE)[[1L]])
  if (length(fields) < 2L || !nzchar(fields[[2L]])) {
    return(NA_character_)
  }

  fields[[2L]]
}

value_or_fallback <- function(value, fallback) {
  if (is.na(value) || !nzchar(value)) fallback else value
}

empty_artifact_observations <- function() {
  data.frame(
    cache_root = character(),
    relative_path = character(),
    filename = character(),
    size_bytes = numeric(),
    modified_at = character(),
    sha256 = character(),
    archive_type = character(),
    package = character(),
    version = character(),
    built = character(),
    platform = character(),
    needs_compilation = logical(),
    status = character(),
    error = character(),
    stringsAsFactors = FALSE
  )
}

empty_cache_observations <- function() {
  observations <- empty_artifact_observations()
  observations$priority <- integer()
  observations
}
