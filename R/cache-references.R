# Read only runner fields, including paths that no longer exist. Loading a
# checkpoint for inspection must never run recovery or follow saved paths.
audit_record <- function(path) {
  value <- readRDS(path)
  public <- inherits(
    value,
    c("revdep_plan", "revdep_prepared", "revdep_result")
  )
  format <- if (public) class(value)[1L] else value[["version"]]
  if (
    !public &&
      (!is.character(format) ||
        length(format) != 1L ||
        !grepl("^revdeprunner-(prepare|check)-state/v[0-9]+$", format))
  ) {
    stop("Unrecognized runner record.", call. = FALSE)
  }
  plan <- if (inherits(value, "revdep_plan")) value else value$plan
  context <- value$context
  paths <- context$path_plan
  gate <- value$gate
  init <- value$initialization
  evidence <- value$evidence
  references <- list(
    provider = c(
      attr(plan, "cache_roots", exact = TRUE),
      plan$requirements$cache_source,
      paths$source_cache_roots
    ),
    workspace = c(
      paths$paths$path[paths$paths$role == "run"],
      init$paths$root,
      evidence$run_root
    ),
    archive = c(
      value$baseline$path,
      init$baseline$path,
      evidence$baseline$path,
      context$binary_reuse$cache_paths,
      unlist(lapply(gate$source_preparations, "[[", "binary_path")),
      unlist(lapply(gate$source_acquisitions, "[[", "cache_path"))
    ),
    checkpoint = c(
      evidence$checkpoint,
      evidence$original_checkpoint,
      evidence$previous_checkpoint,
      value$original_checkpoint,
      value$previous_checkpoint
    )
  )
  references <- lapply(references, function(x) {
    unique(x[!is.na(x) & nzchar(x)])
  })
  list(
    format = format,
    references = data.frame(
      record = rep.int(path, sum(lengths(references))),
      kind = rep(names(references), lengths(references)),
      path = as.character(unlist(references, use.names = FALSE))
    )
  )
}

audit_records <- function(paths, records) {
  checkpoints <- grep(
    "/checkpoints/(prepare-|check-|comparison-attempt-)[^/]+[.]rds$",
    paths,
    value = TRUE
  )
  paths <- unique(c(checkpoints, records))
  info <- data.frame(path = paths, format = rep(NA_character_, length(paths)))
  info$error <- info$format
  references <- list(data.frame(
    record = character(),
    kind = character(),
    path = character()
  ))
  for (i in seq_along(paths)) {
    entry <- tryCatch(
      audit_record(paths[[i]]),
      error = identity,
      warning = identity
    )
    if (inherits(entry, "condition")) {
      info$error[[i]] <- conditionMessage(entry)
    } else {
      info$format[[i]] <- entry$format
      references[[length(references) + 1L]] <- entry$references
    }
  }
  list(records = info, references = do.call(rbind, references))
}

audit_workspaces <- function(files, references) {
  configured <- normalizePath(revdep_storage_paths()$runs, mustWork = FALSE)
  # A scan can include several historical data and runs roots.
  relative <- substring(files$path, nchar(files$root) + 2L)
  run <- sub("^((?:.*?/)?runs/[^/]+)/.*$", "\\1", relative, perl = TRUE)
  current <- files$root == configured | basename(files$root) == "runs"
  run[current] <- sub("/.*$", "", relative[current])
  rows <- which(run != relative)
  run <- file.path(files$root, run)
  groups <- split(rows, run[rows])
  recorded <- references$path[references$kind == "workspace"]
  data.frame(
    path = as.character(names(groups)),
    allocated_bytes = vapply(
      groups,
      function(i) sum(files$allocated_bytes[i]),
      numeric(1L)
    ),
    last_modified = as.POSIXct(
      vapply(
        groups,
        function(i) {
          as.numeric(max(files$modified[i]))
        },
        numeric(1L)
      ),
      origin = "1970-01-01",
      tz = "UTC"
    ),
    referenced = vapply(
      names(groups),
      function(path) {
        any(recorded == path | startsWith(recorded, paste0(path, "/")))
      },
      logical(1L)
    ),
    row.names = NULL
  )
}
