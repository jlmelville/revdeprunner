#' Plan a reverse-dependency check
#'
#' Discover reverse dependencies and estimate the preparation work without
#' downloading, building, or checking packages. Direct reverse dependencies
#' are always selected. Recursive-strong-only targets are opt-in and can be
#' selected by name or limited with a reproducible sample.
#'
#' @param package Path to the development package checkout.
#' @param recursive Include recursive strong reverse dependencies as candidates.
#' @param max_recursive Optional maximum number of recursive-only targets to
#'   select. All direct targets remain selected.
#' @param sample_seed Optional non-negative integer used to choose a different
#'   recursive sample with `max_recursive`. Repeating a seed reproduces the
#'   sample for the same package and repository snapshot.
#' @param recursive_packages Optional character vector of exact, case-sensitive
#'   recursive-only package names. With `recursive = TRUE`, all direct targets
#'   and exactly these additional packages are selected. Use `character()`
#'   for no additional packages. Each name must be a recursive-only candidate
#'   in the current snapshot. Incompatible with `max_recursive` and
#'   `sample_seed`.
#' @param cache Cache directories to inspect for compatible binaries and source
#'   archives matching the frozen repository checksum. `NULL`
#'   uses the ordinary `crancache` directory and the current runner-managed
#'   binary and source caches when they exist. Automatic binary reuse needs
#'   a local build record matching the frozen source checksum, the build
#'   environment and the hard dependencies used for installation. Explicit
#'   paths replace default discovery and trust compatible external binaries
#'   even without such records. Binaries in the runner's data directory
#'   always need a matching record. Use `character()` to skip provider directories.
#' @param repos Named source repository base URLs. `NULL` combines the
#'   configured repositories with the standard Bioconductor repositories. An
#'   explicit value is used exactly. When a named `CRAN` repository is present,
#'   reverse targets default to CRAN. All repositories supply dependencies.
#' @param target_repos Names in `repos` to search for reverse dependencies.
#'   For example, `c("CRAN", "BioCsoft")` includes Bioconductor software.
#'   When included, CRAN keeps priority for duplicate target names. Other
#'   ties follow `repos` order. With no named CRAN, all repositories are
#'   searched by default.
#'
#' @return A `revdep_plan` list with `summary`, `targets`, `requirements`,
#'   `unavailable`, `repository_alternates`, and `workload` tables. Per-target requirement
#'   counts overlap; use `summary` for totals over unique selected targets and
#'   their installation dependencies in `requirements`. Declared system
#'   requirements are metadata clues, not a
#'   platform-readiness check. Repository-unavailable `Suggests` remain in
#'   `unavailable`, but do not enter preparation requirements.
#'   `summary$baseline_repository` identifies the released subject's origin.
#'   `summary$failed_indexes` lists inaccessible dependency-only indexes.
#'   An inaccessible target index stops planning. A complete search with no
#'   targets returns an empty plan that you can inspect.
#'
#' @details
#' `workload` explains the selected targets and their direct dependency roots.
#' Its columns are `target`, `relationship`, `root`, `requirements`,
#' `native_requirements`, and `source_builds`. Rows with `relationship = "target"`
#' count the target itself and its installation dependencies. Other rows count
#' a direct dependency root and its reachable installation dependencies, using
#' the same frozen dependency policy. Base packages, the supplied subject, and
#' unavailable packages do not count as preparation requirements. Counts overlap
#' across roots and targets; they are not estimates of packages saved by dropping
#' a dependency. Native counts mean packages declaring `NeedsCompilation: yes`;
#' source-build counts reflect cache availability at planning time.
#' `targets$preparation_requirements` counts the target's dependencies.
#' The corresponding target row of `workload` also counts the target itself.
#'
#' Preparation creates reusable dependency binaries. Comparison still runs source
#' checks of each selected target against both released and development versions
#' of the subject, including target compilation when needed.
#'
#' @examples
#' \dontrun{
#' plan <- revdep_plan("/path/to/package")
#' plan$summary
#'
#' sampled <- revdep_plan(
#'   "/path/to/package",
#'   recursive = TRUE,
#'   max_recursive = 20
#' )
#' sampled$targets
#' }
#' @export
revdep_plan <- function(
  package,
  recursive = FALSE,
  max_recursive = NULL,
  sample_seed = NULL,
  cache = NULL,
  repos = NULL,
  recursive_packages = NULL,
  target_repos = NULL
) {
  package_root <- normalize_runtime_anchor(package, "package")
  package_description <- revdep_plan_description(package_root)
  candidate_dependencies <- read_candidate_dependencies(package_root)
  settings <- revdep_plan_settings(
    recursive,
    max_recursive,
    sample_seed,
    recursive_packages
  )
  repositories <- revdep_plan_repositories(repos)

  target_repos <- normalize_target_repos(target_repos, repositories$bases)
  database <- revdep_plan_package_database(repositories$bases)
  failed <- attr(database, "failed_indexes", exact = TRUE)
  missing <- intersect(
    target_repo_names(target_repos, repositories$bases),
    failed
  )
  if (length(missing)) {
    locations <- sprintf("%s (%s)", missing, repositories$contrib[missing])
    stop(
      "Target index unavailable for ",
      paste(locations, collapse = ", "),
      ". Check the repositories and rerun revdep_plan().",
      call. = FALSE
    )
  }
  if (length(failed)) {
    warning(
      "Dependency indexes unavailable: ",
      paste(failed, collapse = ", "),
      call. = FALSE
    )
  }
  canonical <- revdep_plan_canonical_rows(database, repositories$contrib)
  enriched <- revdep_plan_system_requirements(
    canonical$database,
    repositories$contrib
  )
  snapshot <- new_repository_snapshot(repositories$contrib, enriched$database)
  package_name <- package_description[["Package"]]
  baseline <- revdep_plan_baseline(package_name, snapshot)
  cohort <- new_reverse_dependency_cohort(package_name, snapshot, target_repos)

  targets <- revdep_plan_targets(cohort, snapshot, settings)
  selected_targets <- cohort$targets[
    match(targets$package[targets$selected], cohort$targets$package),
    ,
    drop = FALSE
  ]
  validate_candidate_dependency_versions(
    candidate_dependencies,
    snapshot,
    selected_targets$package,
    cohort$target_repos
  )
  discovered <- discover_dependency_universe(
    selected_targets,
    snapshot$packages,
    package_name,
    rownames(utils::installed.packages(priority = "base")),
    snapshot$repositories,
    candidate_dependencies,
    cohort$target_repos
  )
  cache_roots <- revdep_plan_cache_roots(cache)
  requirements <- revdep_plan_requirements(
    discovered,
    snapshot,
    cache_roots,
    selected_targets,
    cohort,
    trust_external = !is.null(cache)
  )
  unavailable <- revdep_plan_unavailable(discovered)
  targets <- revdep_plan_target_burden(targets, discovered, requirements)
  summary <- revdep_plan_summary(
    package_description,
    baseline,
    snapshot,
    settings,
    targets,
    requirements,
    unavailable,
    canonical$alternates,
    enriched$status,
    cache_roots
  )

  summary$failed_indexes <- paste(failed, collapse = ", ")
  plan <- structure(
    list(
      summary = summary,
      targets = targets,
      requirements = requirements,
      unavailable = unavailable,
      repository_alternates = canonical$alternates,
      workload = revdep_plan_workload(targets, requirements, discovered)
    ),
    class = "revdep_plan"
  )
  attr(plan, "package_root") <- package_root
  attr(plan, "snapshot") <- snapshot
  attr(plan, "cohort") <- cohort
  attr(plan, "selected_targets") <- selected_targets
  attr(plan, "discovered") <- discovered
  attr(plan, "failed_indexes") <- failed
  attr(plan, "cache_roots") <- cache_roots
  attr(plan, "trust_external") <- !is.null(cache)
  attr(plan, "candidate_dependencies") <- candidate_dependencies
  plan
}

#' @export
print.revdep_plan <- function(x, ...) {
  summary <- x$summary[1L, , drop = FALSE]
  discovered <- attr(x, "discovered", exact = TRUE)
  cat(sprintf(
    "Reverse-dependency plan for %s %s (repository baseline %s)\n",
    summary$package,
    summary$development_version,
    summary$baseline_version
  ))
  cat(sprintf("Baseline repository: %s\n", summary$baseline_repository))
  if (isTRUE(nzchar(summary$failed_indexes))) {
    cat(sprintf("Unavailable dependency indexes: %s\n", summary$failed_indexes))
  }
  target_repos <- target_repo_names(
    attr(x, "cohort")$target_repos,
    attr(x, "snapshot")$repositories
  )
  cat(sprintf(
    "Target repositories: %s\n",
    paste(target_repos, collapse = ", ")
  ))
  cat(sprintf(
    "Targets: %d selected (%d direct; %d recursive-only candidates)\n",
    summary$selected_targets,
    summary$direct_targets,
    summary$recursive_only_targets
  ))
  cat(sprintf(
    "Preparation: %d requirements; %d reusable; %d source builds (%d native)\n",
    summary$preparation_requirements,
    summary$reusable_binaries,
    summary$source_builds,
    summary$native_source_builds
  ))
  if (any(x$targets$selected & x$targets$role == "recursive-strong-only")) {
    direct <- x$targets$package[x$targets$role == "direct"]
    dependencies <- discovered$dependencies
    direct_dependencies <- dependencies$dependency[
      dependencies$target %in% direct & dependencies$disposition == "install"
    ]
    added <- !x$requirements$package %in% c(direct, direct_dependencies)
    cat(sprintf(
      "Selected recursive targets add %d unique packages to the direct-only plan (%d to build from source)\n",
      sum(added),
      sum(x$requirements$action[added] == "download-build")
    ))
  }
  if (summary$unavailable_references > 0L) {
    cat(sprintf(
      "Unavailable repository references: %d\n",
      summary$unavailable_references
    ))
  }
  workload <- x$workload
  if (is.null(workload)) {
    workload <- revdep_plan_workload(
      x$targets,
      x$requirements,
      discovered
    )
  }
  target_rows <- workload[workload$relationship == "target", , drop = FALSE]
  if (nrow(target_rows)) {
    cat("Largest target workloads (shared packages overlap):\n")
    for (row in seq_len(min(3L, nrow(target_rows)))) {
      item <- target_rows[row, ]
      cat(sprintf(
        "  %s: %d to prepare, including the target (%d declaring compilation)\n",
        item$target,
        item$requirements,
        item$native_requirements
      ))
    }
    roots <- workload[workload$relationship != "target", , drop = FALSE]
    if (nrow(roots)) {
      cat(
        "Largest dependency roots (shared packages overlap):\n"
      )
      for (row in seq_len(min(3L, nrow(roots)))) {
        item <- roots[row, ]
        cat(sprintf(
          "  %s %s %s: %d to prepare (%d declaring compilation)\n",
          item$target,
          item$relationship,
          item$root,
          item$requirements,
          item$native_requirements
        ))
      }
    }
    cat(
      "Comparison checks build each selected target from source on both old/new sides; dependency binaries are reused.\n"
    )
  }
  invisible(x)
}

revdep_plan_workload <- function(targets, requirements, discovered) {
  rows <- list()
  compiled <- requirements$package[requirements$needs_compilation == "yes"]
  add <- function(target, relationship, root, packages) {
    packages <- intersect(packages, requirements$package)
    data.frame(
      target = target,
      relationship = relationship,
      root = root,
      requirements = as.integer(length(packages)),
      native_requirements = as.integer(sum(packages %in% compiled)),
      source_builds = as.integer(sum(
        requirements$action[match(packages, requirements$package)] ==
          "download-build"
      )),
      stringsAsFactors = FALSE
    )
  }
  for (target in targets$package[targets$selected]) {
    edges <- discovered$edges[discovered$edges$target == target, , drop = FALSE]
    installed <- discovered$dependencies$dependency[
      discovered$dependencies$target == target &
        discovered$dependencies$disposition == "install"
    ]
    rows[[length(rows) + 1L]] <- add(
      target,
      "target",
      target,
      c(target, installed)
    )
    direct <- edges[edges$from_package == target, , drop = FALSE]
    recursive <- edges[edges$from_package != target, , drop = FALSE]
    adjacency <- split(recursive$dependency, recursive$from_package)
    for (index in seq_len(nrow(direct))) {
      pending <- direct$dependency[[index]]
      visited <- character()
      while (length(pending)) {
        node <- pending[[1L]]
        pending <- pending[-1L]
        if (node == target || node %in% visited) {
          next
        }
        visited <- c(visited, node)
        pending <- unique(c(pending, adjacency[[node]]))
      }
      row <- add(
        target,
        direct$relationship[[index]],
        direct$dependency[[index]],
        visited
      )
      if (row$requirements > 0L) rows[[length(rows) + 1L]] <- row
    }
  }
  if (!length(rows)) {
    return(data.frame(
      target = character(),
      relationship = character(),
      root = character(),
      requirements = integer(),
      native_requirements = integer(),
      source_builds = integer()
    ))
  }
  table <- do.call(rbind, rows)
  table <- table[
    order(
      -table$requirements,
      table$target,
      table$relationship,
      table$root,
      method = "radix"
    ),
    ,
    drop = FALSE
  ]
  rownames(table) <- NULL
  table
}

revdep_plan_description <- function(package_root) {
  description <- tryCatch(
    read.dcf(
      file.path(package_root, "DESCRIPTION"),
      fields = c(
        "Package",
        "Version"
      )
    ),
    error = function(error) {
      stop("Unable to read the package DESCRIPTION.", call. = FALSE)
    }
  )
  if (
    nrow(description) != 1L ||
      anyNA(description) ||
      any(!nzchar(description))
  ) {
    stop(
      "The package DESCRIPTION must contain Package and Version.",
      call. = FALSE
    )
  }
  c(
    Package = validate_package_name(description[[1L, "Package"]]),
    Version = validate_package_version(description[[1L, "Version"]])
  )
}

revdep_plan_settings <- function(
  recursive,
  max_recursive,
  sample_seed,
  recursive_packages
) {
  if (!is.logical(recursive) || length(recursive) != 1L || is.na(recursive)) {
    stop("`recursive` must be `TRUE` or `FALSE`.", call. = FALSE)
  }
  max_recursive <- revdep_plan_integer(max_recursive, "max_recursive")
  sample_seed <- revdep_plan_integer(sample_seed, "sample_seed")
  settings <- list(
    recursive = recursive,
    max_recursive = max_recursive,
    sample_seed = sample_seed
  )
  if (!is.null(recursive_packages)) {
    if (!recursive) {
      stop("`recursive_packages` requires `recursive = TRUE`.", call. = FALSE)
    }
    if (!is.null(max_recursive) || !is.null(sample_seed)) {
      stop(
        "`recursive_packages` cannot be combined with `max_recursive` or `sample_seed`.",
        call. = FALSE
      )
    }
    if (
      !is.character(recursive_packages) ||
        !is.null(dim(recursive_packages)) ||
        anyNA(recursive_packages) ||
        any(!nzchar(recursive_packages))
    ) {
      stop(
        "`recursive_packages` must be a character vector of package names.",
        call. = FALSE
      )
    }
    # Keep existing checkout checkpoint keys when no names were supplied.
    settings$recursive_packages <- normalize_reverse_dependency_names(
      recursive_packages
    )
  }
  if (!recursive && !is.null(max_recursive)) {
    stop("`max_recursive` requires `recursive = TRUE`.", call. = FALSE)
  }
  if (is.null(max_recursive) && !is.null(sample_seed)) {
    stop("`sample_seed` requires `max_recursive`.", call. = FALSE)
  }
  settings
}

revdep_plan_integer <- function(value, argument) {
  if (is.null(value)) {
    return(NULL)
  }
  if (
    !is.numeric(value) ||
      is.complex(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !is.finite(value) ||
      value < 0 ||
      value != floor(value) ||
      value > .Machine$integer.max
  ) {
    stop(
      sprintf("`%s` must be one non-negative integer or `NULL`.", argument),
      call. = FALSE
    )
  }
  as.integer(value)
}

revdep_plan_repositories <- function(repos) {
  if (is.null(repos)) {
    repos <- revdep_plan_default_repositories()
  }
  if (
    !is.character(repos) ||
      length(repos) == 0L ||
      is.null(names(repos)) ||
      anyNA(repos) ||
      anyNA(names(repos)) ||
      any(!nzchar(repos)) ||
      any(!nzchar(names(repos))) ||
      anyDuplicated(names(repos)) ||
      anyDuplicated(repos)
  ) {
    stop(
      "`repos` must be a named set of unique repository URLs.",
      call. = FALSE
    )
  }
  repos[repos == "@CRAN@"] <- "https://cloud.r-project.org"
  bases <- stats::setNames(
    vapply(unname(repos), validate_contract_text, character(1L), "repos"),
    names(repos)
  )
  contrib <- stats::setNames(
    utils::contrib.url(unname(bases), type = "source"),
    names(bases)
  )
  list(bases = bases, contrib = contrib)
}

revdep_plan_default_repositories <- function() {
  suppressMessages(BiocManager::repositories())
}

revdep_plan_package_database <- function(repos) {
  # A combined query silently drops unreachable repositories. A readable
  # zero-row index, in contrast, is positive evidence of coverage.
  indexes <- lapply(repos, function(repo) {
    # R temporarily suppresses download warnings while trying alternate
    # formats. Let that fallback finish, including restoring its options.
    old <- options(warn = 0L)
    on.exit(options(old))
    warned <- FALSE
    index <- tryCatch(
      withCallingHandlers(
        utils::available.packages(
          repos = repo,
          filters = list(),
          type = "source"
        ),
        warning = function(w) {
          if (getOption("warn") >= 0L) {
            warned <<- TRUE
          }
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) NULL
    )
    if (is.null(index) || (warned && !nrow(index))) NULL else index
  })
  failed <- vapply(indexes, is.null, logical(1L))
  database <- if (all(failed)) {
    data.frame()
  } else {
    do.call(rbind, unname(indexes[!failed]))
  }
  attr(database, "failed_indexes") <- names(repos)[failed]
  database
}

revdep_plan_cran_database <- function() {
  suppressWarnings(tryCatch(
    tools::CRAN_package_db(),
    error = function(error) NULL
  ))
}

revdep_plan_recommended_repository <- function(repository, canonical) {
  canonical <- sub("/+$", "", canonical)
  prefix <- paste0(canonical, "/")
  if (!startsWith(repository, prefix)) {
    return(FALSE)
  }
  relative <- substring(repository, nchar(prefix) + 1L)
  grepl("^[0-9]+(\\.[0-9]+){1,2}/Recommended/?$", relative)
}

revdep_plan_canonical_rows <- function(database, repositories) {
  empty <- data.frame(
    package = character(),
    repository = character(),
    selected_version = character(),
    discarded_version = character(),
    discarded_repository = character(),
    stringsAsFactors = FALSE
  )
  if (
    (!is.matrix(database) && !is.data.frame(database)) ||
      !all(c("Package", "Version", "Repository") %in% colnames(database))
  ) {
    return(list(database = database, alternates = empty))
  }
  packages <- as.data.frame(database, stringsAsFactors = FALSE, optional = TRUE)
  priority <- vapply(
    packages$Repository,
    snapshot_repository_priority,
    integer(1L),
    repositories = repositories
  )
  groups <- split(
    seq_len(nrow(packages)),
    paste(priority, packages$Package, sep = "\r")
  )
  keep <- rep(TRUE, nrow(packages))
  alternates <- list()
  for (rows in unname(groups)) {
    if (length(rows) < 2L) {
      next
    }
    canonical <- rows[
      packages$Repository[rows] == repositories[[priority[[rows[[1L]]]]]]
    ]
    if (length(canonical) != 1L) {
      next
    }
    discarded <- setdiff(rows, canonical)
    recommended <- vapply(
      packages$Repository[discarded],
      revdep_plan_recommended_repository,
      logical(1L),
      canonical = repositories[[priority[[rows[[1L]]]]]]
    )
    if (!all(recommended)) {
      next
    }
    keep[discarded] <- FALSE
    alternates[[length(alternates) + 1L]] <- data.frame(
      package = packages$Package[discarded],
      repository = names(repositories)[priority[discarded]],
      selected_version = packages$Version[canonical],
      discarded_version = packages$Version[discarded],
      discarded_repository = packages$Repository[discarded],
      stringsAsFactors = FALSE
    )
  }
  alternates <- if (length(alternates) == 0L) {
    empty
  } else {
    result <- do.call(rbind, alternates)
    result <- result[
      order(result$repository, result$package, method = "radix"),
      ,
      drop = FALSE
    ]
    rownames(result) <- NULL
    result
  }
  list(database = packages[keep, , drop = FALSE], alternates = alternates)
}

revdep_plan_system_requirements <- function(database, repositories) {
  packages <- as.data.frame(database, stringsAsFactors = FALSE, optional = TRUE)
  packages$SystemRequirements <- rep(NA_character_, nrow(packages))
  packages$SystemRequirementsStatus <- rep("unknown", nrow(packages))
  cran <- repositories[tolower(names(repositories)) == "cran"]
  if (
    !length(cran) ||
      !any(vapply(
        cran,
        function(url) {
          grepl("^https?://", url) && any(startsWith(packages$Repository, url))
        },
        logical(1L)
      ))
  ) {
    return(list(database = packages, status = "skipped"))
  }
  metadata <- revdep_plan_cran_database()
  if (
    is.null(metadata) ||
      !is.data.frame(metadata) ||
      !all(c("Package", "Version") %in% names(metadata))
  ) {
    return(list(database = packages, status = "unavailable"))
  }
  metadata <- as.data.frame(metadata, stringsAsFactors = FALSE, optional = TRUE)
  if (!"SystemRequirements" %in% names(metadata)) {
    metadata$SystemRequirements <- NA_character_
  }
  package_keys <- package_version_key(packages$Package, packages$Version)
  metadata_keys <- package_version_key(metadata$Package, metadata$Version)
  matched <- match(package_keys, metadata_keys)
  repository_names <- names(repositories)[vapply(
    packages$Repository,
    snapshot_repository_priority,
    integer(1L),
    repositories = repositories
  )]
  known <- !is.na(matched) & tolower(repository_names) == "cran"
  system_requirements <- trimws(as.character(
    metadata$SystemRequirements[matched]
  ))
  system_requirements[is.na(system_requirements)] <- NA_character_
  system_requirements[
    !is.na(system_requirements) & !nzchar(system_requirements)
  ] <- NA_character_
  packages$SystemRequirements[known] <- system_requirements[known]
  declared <- known &
    !is.na(packages$SystemRequirements) &
    nzchar(packages$SystemRequirements)
  packages$SystemRequirementsStatus[known] <- "none"
  packages$SystemRequirementsStatus[declared] <- "declared"
  list(database = packages, status = "available")
}

revdep_plan_baseline <- function(package, snapshot) {
  packages <- reverse_dependency_target_packages(
    snapshot$packages,
    snapshot$repositories
  )
  index <- match(package, packages$Package)
  if (is.na(index)) {
    packages <- snapshot$packages[
      !duplicated(snapshot$packages$Package),
      ,
      drop = FALSE
    ]
    index <- match(package, packages$Package)
  }
  if (is.na(index)) {
    stop(
      sprintf(
        "Package `%s` is absent from the configured repositories.",
        package
      ),
      call. = FALSE
    )
  }
  packages[index, , drop = FALSE]
}

revdep_plan_targets <- function(cohort, snapshot, settings) {
  targets <- cohort$targets
  package_rows <- reverse_dependency_target_packages(
    snapshot$packages,
    snapshot$repositories,
    cohort$target_repos
  )
  package_rows <- package_rows[match(targets$package, package_rows$Package), ]
  direct <- targets$role == "direct"
  relationships <- rep(NA_character_, nrow(targets))
  relationships[direct] <- vapply(
    which(direct),
    function(index) {
      fields <- stock_runner_first_level_fields()
      present <- vapply(
        fields,
        function(field) {
          cohort$package %in%
            parse_stock_dependency_field(
              package_rows[[field]][[index]],
              field
            )
        },
        logical(1L)
      )
      paste(fields[present], collapse = ", ")
    },
    character(1L)
  )
  roots <- revdep_plan_roots(cohort, snapshot)
  sample <- revdep_plan_sample(cohort, snapshot$snapshot_id, settings)
  result <- data.frame(
    package = targets$package,
    version = targets$version,
    role = targets$role,
    repository = names(snapshot$repositories)[vapply(
      package_rows$Repository,
      snapshot_repository_priority,
      integer(1L),
      repositories = snapshot$repositories
    )],
    relationship = relationships,
    direct_root_count = as.integer(lengths(roots)),
    direct_roots = vapply(roots, revdep_plan_root_display, character(1L)),
    selected = sample$selected,
    selection_reason = sample$reason,
    sample_rank = sample$rank,
    needs_compilation = vapply(
      seq_len(nrow(package_rows)),
      function(index) source_acquisition_compilation(package_rows[index, ]),
      character(1L)
    ),
    preparation_requirements = rep(NA_integer_, nrow(targets)),
    native_requirements = rep(NA_integer_, nrow(targets)),
    stringsAsFactors = FALSE
  )
  recursive_roots <- roots[targets$role == "recursive-strong-only"]
  root_counts <- table(unlist(recursive_roots))
  if (length(root_counts) > 0L) {
    root_counts <- root_counts[order(
      -as.integer(root_counts),
      names(root_counts),
      method = "radix"
    )]
  }
  attr(result, "root_counts") <- root_counts
  attr(result, "sample_key") <- sample$key
  result
}

revdep_plan_roots <- function(cohort, snapshot) {
  direct <- cohort$targets$package[cohort$targets$role == "direct"]
  recursive <- cohort$targets$package[
    cohort$targets$role == "recursive-strong-only"
  ]
  roots <- stats::setNames(as.list(direct), direct)
  if (length(recursive) == 0L) {
    return(unname(roots[cohort$targets$package]))
  }
  reachable <- tools::package_dependencies(
    direct,
    db = as.matrix(reverse_dependency_target_packages(
      snapshot$packages,
      snapshot$repositories,
      cohort$target_repos
    )),
    which = "strong",
    recursive = "strong",
    reverse = TRUE
  )
  recursive_roots <- lapply(recursive, function(package) {
    selected <- direct[vapply(
      reachable,
      function(packages) package %in% packages,
      logical(1L)
    )]
    if (length(selected) == 0L) {
      stop("A recursive target has no direct-root provenance.", call. = FALSE)
    }
    sort(selected, method = "radix")
  })
  roots[recursive] <- recursive_roots
  unname(roots[cohort$targets$package])
}

revdep_plan_root_display <- function(roots, limit = 8L) {
  if (length(roots) <= limit) {
    return(paste(roots, collapse = ", "))
  }
  paste0(
    paste(roots[seq_len(limit)], collapse = ", "),
    sprintf(", ... (+%d more)", length(roots) - limit)
  )
}

revdep_plan_sample <- function(cohort, snapshot_id, settings) {
  targets <- cohort$targets
  recursive <- which(targets$role == "recursive-strong-only")
  selected <- targets$role == "direct"
  reason <- ifelse(selected, "direct", "recursive-not-requested")
  packages <- settings$recursive_packages
  if (!is.null(packages)) {
    ineligible <- setdiff(packages, targets$package[recursive])
    if (length(ineligible)) {
      stop(
        "Not recursive-only candidates in this snapshot: ",
        paste(ineligible, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    chosen <- targets$package %in% packages
    reason[chosen] <- "recursive-named"
    return(list(
      selected = selected | chosen,
      reason = reason,
      rank = rep(NA_integer_, nrow(targets)),
      key = NA_character_
    ))
  }
  seed <- if (is.null(settings$sample_seed)) {
    "default"
  } else {
    as.character(settings$sample_seed)
  }
  key <- record_identity(
    "revdeprunner-recursive-sample-key/v1",
    c(snapshot_id = snapshot_id, package = cohort$package, seed = seed)
  )
  scores <- vapply(
    targets$package[recursive],
    function(package) {
      digest::digest(
        charToRaw(paste(key, package, sep = "\n")),
        algo = "sha256",
        serialize = FALSE
      )
    },
    character(1L)
  )
  order_index <- order(scores, targets$package[recursive], method = "radix")
  ranks <- integer(length(recursive))
  ranks[order_index] <- seq_along(order_index)
  if (settings$recursive) {
    limit <- if (is.null(settings$max_recursive)) {
      length(recursive)
    } else {
      min(settings$max_recursive, length(recursive))
    }
    chosen <- recursive[ranks <= limit]
    selected[chosen] <- TRUE
    reason[recursive] <- "outside-recursive-bound"
    reason[chosen] <- "recursive-selected"
  }
  list(
    selected = selected,
    reason = reason,
    rank = replace(rep(NA_integer_, nrow(targets)), recursive, ranks),
    key = key
  )
}

revdep_plan_cache_roots <- function(cache) {
  if (is.null(cache)) {
    cache <- revdep_plan_default_cache_roots()
  }
  if (!is.character(cache) || anyNA(cache) || any(!nzchar(cache))) {
    stop(
      "`cache` must contain directory paths, `character()`, or `NULL`.",
      call. = FALSE
    )
  }
  if (length(cache) == 0L) {
    return(character())
  }
  roots <- vapply(cache, normalize_cache_root, character(1L))
  if (anyDuplicated(roots)) {
    stop("`cache` paths must be unique.", call. = FALSE)
  }
  unname(roots)
}

revdep_plan_default_cache_roots <- function() {
  roots <- character()
  if (requireNamespace("crancache", quietly = TRUE)) {
    candidate <- tryCatch(
      get("get_cache_dir", asNamespace("crancache"))(),
      error = function(error) NA_character_
    )
    if (!is.na(candidate) && dir.exists(candidate)) {
      roots <- candidate
    }
  }
  roots <- c(roots, revdep_plan_runner_cache_roots())
  unique(roots)
}

revdep_plan_runner_cache_roots <- function() {
  data_root <- Sys.getenv(
    "REVDEP_RUNNER_DATA",
    unset = tools::R_user_dir("revdeprunner", "data")
  )
  if (!nzchar(data_root)) {
    return(character())
  }
  data_root <- path.expand(data_root)
  candidates <- c(
    runner_source_cache_contrib_path(data_root),
    runner_binary_cache_contrib_path(data_root)
  )
  available <- vapply(
    candidates,
    function(root) dir.exists(root) && file.exists(file.path(root, "PACKAGES")),
    logical(1L)
  )
  vapply(candidates[available], normalize_cache_root, character(1L))
}

revdep_requirement_identities <- function(targets, dependencies) {
  requirements <- dependencies[c("dependency", "version")]
  names(requirements)[[1L]] <- "package"
  requirements <- rbind(targets[c("package", "version")], requirements)
  requirements <- requirements[
    !duplicated(requirements$package),
    ,
    drop = FALSE
  ]
  requirements <- requirements[
    order(requirements$package, method = "radix"),
    ,
    drop = FALSE
  ]
  rownames(requirements) <- NULL
  requirements
}

revdep_plan_requirements <- function(
  discovered,
  snapshot,
  cache_roots,
  targets,
  cohort,
  trust_external
) {
  dependencies <- discovered$dependencies[
    discovered$dependencies$disposition == "install",
    ,
    drop = FALSE
  ]
  requirements <- revdep_requirement_identities(targets, dependencies)
  if (nrow(requirements) == 0L) {
    return(data.frame(
      package = character(),
      version = character(),
      required_by = integer(),
      needs_compilation = character(),
      system_requirements_status = character(),
      system_requirements = character(),
      action = character(),
      cache_source = character(),
      stringsAsFactors = FALSE
    ))
  }
  required_by <- table(dependencies$dependency)
  requirements$required_by <- as.integer(required_by[requirements$package])
  requirements$required_by[is.na(requirements$required_by)] <- 0L
  packages <- preparation_package_rows(
    snapshot$packages,
    snapshot$repositories,
    targets$package,
    cohort$target_repos
  )
  packages <- packages[match(requirements$package, packages$Package), ]
  requirements$needs_compilation <- vapply(
    seq_len(nrow(packages)),
    function(index) source_acquisition_compilation(packages[index, ]),
    character(1L)
  )
  requirements$system_requirements_status <- packages$SystemRequirementsStatus
  requirements$system_requirements <- packages$SystemRequirements

  requests <- requirements[c("package", "version")]
  artifacts <- select_cached_binaries(
    observe_cache_roots(cache_roots, requests),
    binary_build_graph(
      binary_source_inputs(requests, packages),
      discovered,
      cohort,
      snapshot,
      revdep_compatibility_lane()
    ),
    Sys.getenv(
      "REVDEP_RUNNER_DATA",
      unset = tools::R_user_dir("revdeprunner", "data")
    ),
    trust_external
  )
  hit <- match(requirements$package, artifacts$package)
  requirements$action <- ifelse(is.na(hit), "download-build", "reuse")
  requirements$cache_source <- artifacts$cache_root[hit]
  rownames(requirements) <- NULL
  requirements
}

revdep_plan_r_major_minor <- function() {
  sub("^([0-9]+[.][0-9]+).*$", "\\1", as.character(getRversion()))
}

revdep_plan_unavailable <- function(discovered) {
  unavailable <- discovered$dependencies[
    discovered$dependencies$disposition == "unavailable",
    c("target", "dependency"),
    drop = FALSE
  ]
  if (nrow(unavailable) == 0L) {
    return(data.frame(
      dependency = character(),
      relationship = character(),
      affected_targets = character(),
      stringsAsFactors = FALSE
    ))
  }
  edges <- merge(
    unavailable,
    discovered$edges,
    by.x = c("target", "dependency"),
    by.y = c("target", "dependency"),
    all.x = TRUE,
    sort = FALSE
  )
  groups <- split(
    seq_len(nrow(edges)),
    paste(edges$dependency, edges$relationship, sep = "\r")
  )
  rows <- lapply(unname(groups), function(index) {
    data.frame(
      dependency = edges$dependency[index[[1L]]],
      relationship = edges$relationship[index[[1L]]],
      affected_targets = paste(
        sort(unique(edges$target[index]), method = "radix"),
        collapse = ", "
      ),
      stringsAsFactors = FALSE
    )
  })
  result <- do.call(rbind, rows)
  result <- result[
    order(result$dependency, result$relationship, method = "radix"),
    ,
    drop = FALSE
  ]
  rownames(result) <- NULL
  result
}

revdep_plan_target_burden <- function(targets, discovered, requirements) {
  install <- discovered$dependencies[
    discovered$dependencies$disposition == "install",
    c("target", "dependency"),
    drop = FALSE
  ]
  compiled <- requirements$package[requirements$needs_compilation == "yes"]
  for (index in which(targets$selected)) {
    dependencies <- unique(install$dependency[
      install$target == targets$package[[index]]
    ])
    targets$preparation_requirements[[index]] <- length(dependencies)
    targets$native_requirements[[index]] <- sum(dependencies %in% compiled)
  }
  targets
}

revdep_plan_summary <- function(
  package_description,
  baseline,
  snapshot,
  settings,
  targets,
  requirements,
  unavailable,
  alternates,
  metadata_status,
  cache_roots
) {
  selected <- targets$selected
  recursive <- targets$role == "recursive-strong-only"
  root_table <- attr(targets, "root_counts")
  sample_key <- attr(targets, "sample_key")
  data.frame(
    package = package_description[["Package"]],
    development_version = package_description[["Version"]],
    baseline_version = baseline$Version[[1L]],
    baseline_repository = names(snapshot$repositories)[[
      snapshot_repository_priority(
        baseline$Repository[[1L]],
        snapshot$repositories
      )
    ]],
    snapshot_id = snapshot$snapshot_id,
    recursive = settings$recursive,
    max_recursive = if (is.null(settings$max_recursive)) {
      NA_integer_
    } else {
      settings$max_recursive
    },
    sample_seed = if (is.null(settings$sample_seed)) {
      NA_integer_
    } else {
      settings$sample_seed
    },
    sample_key = sample_key,
    direct_targets = sum(targets$role == "direct"),
    recursive_only_targets = sum(recursive),
    selected_targets = sum(selected),
    compiled_targets = sum(
      selected & targets$needs_compilation == "yes"
    ),
    preparation_requirements = nrow(requirements),
    reusable_binaries = sum(requirements$action == "reuse"),
    source_builds = sum(requirements$action == "download-build"),
    native_source_builds = sum(
      requirements$action == "download-build" &
        requirements$needs_compilation == "yes"
    ),
    declared_system_requirements = sum(
      requirements$system_requirements_status == "declared"
    ),
    unknown_compilation_metadata = sum(
      requirements$needs_compilation == "unknown"
    ),
    unknown_system_requirements = sum(
      requirements$system_requirements_status == "unknown"
    ),
    unavailable_references = length(unique(unavailable$dependency)),
    largest_recursive_root = if (length(root_table) == 0L) {
      NA_character_
    } else {
      names(root_table)[[1L]]
    },
    largest_recursive_root_targets = if (length(root_table) == 0L) {
      0L
    } else {
      as.integer(root_table[[1L]])
    },
    repository_alternates = nrow(alternates),
    cran_metadata = metadata_status,
    cache_roots = length(cache_roots),
    stringsAsFactors = FALSE
  )
}

validate_public_revdep_plan <- function(plan) {
  fields <- c(
    "summary",
    "targets",
    "requirements",
    "unavailable",
    "repository_alternates"
  )
  package_root <- attr(plan, "package_root", exact = TRUE)
  snapshot <- attr(plan, "snapshot", exact = TRUE)
  cohort <- attr(plan, "cohort", exact = TRUE)
  selected <- attr(plan, "selected_targets", exact = TRUE)
  discovered <- attr(plan, "discovered", exact = TRUE)
  cache_roots <- attr(plan, "cache_roots", exact = TRUE)
  candidate_dependencies <- attr(plan, "candidate_dependencies", exact = TRUE)
  if (is.null(attr(plan, "trust_external", exact = TRUE))) {
    stop(
      "This saved plan predates build verification. Recreate it with revdep_plan().",
      call. = FALSE
    )
  }
  if (
    !inherits(plan, "revdep_plan") ||
      !is.list(plan) ||
      !(identical(names(plan), fields) ||
        identical(names(plan), c(fields, "workload"))) ||
      !is.data.frame(plan$summary) ||
      nrow(plan$summary) != 1L ||
      !is.data.frame(plan$targets) ||
      !is.data.frame(plan$requirements) ||
      !is.data.frame(plan$unavailable) ||
      !is.data.frame(plan$repository_alternates) ||
      !(isTRUE(attr(plan, "trust_external")) ||
        isFALSE(attr(plan, "trust_external"))) ||
      !is.character(cache_roots)
  ) {
    stop("`package` is not a valid `revdep_plan` object.", call. = FALSE)
  }
  package_root <- normalize_runtime_anchor(package_root, "package")
  if (
    !identical(
      candidate_dependencies,
      read_candidate_dependencies(package_root)
    )
  ) {
    stop(
      "The candidate's dependency requirements have changed since planning. Prepare again before checking.",
      call. = FALSE
    )
  }
  validate_reverse_dependency_cohort(cohort, snapshot)
  selected <- normalize_selected_dependency_targets(selected, cohort)
  validate_candidate_dependency_versions(
    candidate_dependencies,
    snapshot,
    selected$package,
    cohort$target_repos
  )
  selected_rows <- plan$targets$selected
  if (!is.logical(selected_rows) || anyNA(selected_rows)) {
    stop("`package` is not a valid `revdep_plan` object.", call. = FALSE)
  }
  baseline <- revdep_plan_baseline(cohort$package, snapshot)
  baseline_repo <- names(snapshot$repositories)[[
    snapshot_repository_priority(
      baseline$Repository[[1L]],
      snapshot$repositories
    )
  ]]
  rows <- reverse_dependency_target_packages(
    snapshot$packages,
    snapshot$repositories,
    cohort$target_repos
  )
  urls <- rows$Repository[match(cohort$targets$package, rows$Package)]
  origins <- names(snapshot$repositories)[vapply(
    urls,
    snapshot_repository_priority,
    integer(1L),
    repositories = snapshot$repositories
  )]
  if (
    !all(names(cohort$targets) %in% names(plan$targets)) ||
      !all(c("package", "version") %in% names(plan$requirements)) ||
      !identical(plan$targets[names(cohort$targets)], cohort$targets) ||
      !identical(plan$targets$repository, origins) ||
      !identical(plan$summary$baseline_version, baseline$Version[[1L]]) ||
      !identical(plan$summary$baseline_repository, baseline_repo) ||
      !identical(
        plan$summary$failed_indexes,
        paste(attr(plan, "failed_indexes", exact = TRUE), collapse = ", ")
      )
  ) {
    stop(
      "`package` is not a valid `revdep_plan` object. Recreate it with revdep_plan().",
      call. = FALSE
    )
  }
  expected_discovered <- discover_dependency_universe(
    selected,
    snapshot$packages,
    cohort$package,
    rownames(utils::installed.packages(priority = "base")),
    snapshot$repositories,
    candidate_dependencies,
    cohort$target_repos
  )
  description <- revdep_plan_description(package_root)
  if (
    !identical(selected$package, plan$targets$package[selected_rows]) ||
      !identical(
        plan$requirements[c("package", "version")],
        revdep_requirement_identities(
          selected,
          expected_discovered$dependencies[
            expected_discovered$dependencies$disposition == "install",
            ,
            drop = FALSE
          ]
        )
      ) ||
      !identical(discovered, expected_discovered) ||
      !identical(plan$summary$package, description[["Package"]]) ||
      !identical(plan$summary$snapshot_id, snapshot$snapshot_id) ||
      !identical(plan$summary$selected_targets, nrow(selected)) ||
      !identical(attr(plan, "package_root", exact = TRUE), package_root)
  ) {
    stop("`package` is not a valid `revdep_plan` object.", call. = FALSE)
  }
  if (
    "workload" %in%
      names(plan) &&
      !identical(
        plan$workload,
        revdep_plan_workload(plan$targets, plan$requirements, discovered)
      )
  ) {
    stop(
      "Plan workload explanation differs from its frozen dependencies.",
      call. = FALSE
    )
  }
  invisible(plan)
}
