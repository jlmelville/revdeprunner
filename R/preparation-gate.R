prepare_dependency_universe <- function(
  source_plan,
  universe,
  cohort,
  snapshot,
  binary_reuse,
  lane,
  path_plan,
  r_executable,
  baseline_source,
  previous = NULL,
  timeout_seconds = 600L,
  checkpoint = NULL,
  verbose = FALSE
) {
  context <- list(
    source_plan = source_plan,
    universe = universe,
    cohort = cohort,
    snapshot = snapshot,
    binary_reuse = binary_reuse,
    lane = lane,
    path_plan = path_plan,
    r_executable = r_executable
  )
  revdep_progress_phase(
    verbose,
    "Validating preparation context",
    validate_preparation_gate_context(context)
  )
  timeout_seconds <- normalize_source_preparation_timeout(timeout_seconds)
  execution_steps <- preparation_dependency_steps(universe, snapshot)
  execution_order <- setdiff(execution_steps, universe$runner_supplied)
  if (!is.null(previous)) {
    revdep_progress_phase(
      verbose,
      "Validating saved preparation",
      validate_preparation_gate_record(
        previous,
        context,
        require_hit_install_attempts = FALSE,
        execution_order = execution_order
      )
    )
  }

  source_packages <- source_plan$sources$package[
    source_plan$sources$build_required == "true"
  ]
  source_acquisitions <- lapply(source_packages, function(package) {
    revdep_progress(verbose, "Acquiring source: %s.", package)
    prior <- if (is.null(previous)) {
      NULL
    } else {
      previous$source_acquisitions[[package]]
    }
    acquire_source_artifact_in_context(
      package,
      source_plan,
      path_plan,
      previous = prior,
      cache_observations = binary_reuse$observations
    )
  })
  names(source_acquisitions) <- source_packages

  attempts <- if (is.null(previous)) {
    list()
  } else {
    preparation_gate_attempt_records(previous$report$attempts)
  }
  source_preparations <- if (is.null(previous)) {
    list()
  } else {
    Filter(
      function(preparation) {
        preparation_gate_reusable_source(preparation, path_plan)
      },
      previous$source_preparations
    )
  }
  requirements <- preparation_required_packages(source_plan$requirements)
  results <- stats::setNames(
    lapply(seq_len(nrow(requirements)), function(row) {
      package <- requirements$package[[row]]
      if (!is.null(previous)) {
        prior <- previous$report$results[
          previous$report$results$package == package,
          ,
          drop = FALSE
        ]
        rownames(prior) <- NULL
        if (
          identical(prior$outcome, "prepared") ||
            package %in% names(source_preparations)
        ) {
          return(prior)
        }
      }
      preparation_gate_pending_result(package, requirements$version[[row]])
    }),
    requirements$package
  )
  processed <- 0L
  cached <- execution_order[
    execution_order %in%
      c(
        names(source_preparations),
        names(binary_reuse$selections)[vapply(
          binary_reuse$selections,
          function(selection) identical(selection$status, "selected"),
          logical(1L)
        )]
      )
  ]
  checkpoint_dirty <- is.null(previous) ||
    !identical(source_acquisitions, previous$source_acquisitions) ||
    !identical(source_preparations, previous$source_preparations)
  save_progress <- function(changed = TRUE, scratch = NULL) {
    revdep_progress(
      verbose,
      "Preparation: %d/%d packages processed; %d/%d ready.",
      processed,
      length(results),
      sum(vapply(
        results,
        function(result) identical(result$outcome, "prepared"),
        logical(1L)
      )),
      length(results)
    )
    if (!is.null(checkpoint) && (changed || checkpoint_dirty)) {
      checkpoint(preparation_gate_record(
        context,
        source_acquisitions,
        source_preparations,
        attempts,
        results,
        execution_order
      ))
      checkpoint_dirty <<- FALSE
      if (!is.null(scratch)) {
        cleanup_preparation_scratch(scratch)
      }
    }
  }
  build_library <- source_preparation_build_library(path_plan)

  blockers <- preparation_blocker_index(universe)
  graph <- binary_build_graph(
    source_plan$sources,
    universe,
    cohort,
    snapshot,
    lane
  )
  built <- stats::setNames(
    rep(NA_character_, length(execution_steps)),
    execution_steps
  )
  for (package in execution_steps) {
    if (identical(package, universe$runner_supplied)) {
      revdep_progress(verbose, "Installing released subject: %s.", package)
      install_runner_supplied_baseline(
        baseline_source,
        context,
        build_library,
        timeout_seconds,
        verbose = verbose
      )
      built[[package]] <- binary_build_key(graph, package, built)
      next
    }
    processed <- processed + 1L
    version <- requirements$version[requirements$package == package]
    if (is.na(version)) {
      results[[package]] <- preparation_gate_unavailable_result(package)
      save_progress()
      next
    }

    blocker <- preparation_gate_blocker(package, results, blockers)
    if (!is.na(blocker)) {
      if (
        !identical(results[[package]]$outcome, "prepared") &&
          !package %in% names(source_preparations)
      ) {
        results[[package]] <- preparation_gate_blocked_result(
          package,
          version,
          blocker
        )
      }
      save_progress()
      next
    }

    selection <- binary_reuse$selections[[package]]
    if (identical(selection$status, "selected")) {
      revdep_progress(
        verbose,
        "Reusing binary: %s %s (cached package %d/%d).",
        package,
        version,
        match(package, cached),
        length(cached)
      )
      installation <- preparation_gate_install_binary_hit(
        package,
        version,
        selection,
        context,
        build_library,
        timeout_seconds,
        previous,
        verbose = verbose
      )
      attempts <- preparation_gate_append_attempts(
        attempts,
        installation$attempts
      )
      changed <- length(installation$attempts) > 0L ||
        !identical(results[[package]], installation$result)
      results[[package]] <- installation$result
      built[[package]] <- selection$artifact$sha256
      save_progress(changed)
      next
    }

    prior <- if (
      !is.null(previous) &&
        package %in% names(previous$source_preparations) &&
        preparation_gate_reusable_source(
          previous$source_preparations[[package]],
          path_plan
        )
    ) {
      previous$source_preparations[[package]]
    } else {
      NULL
    }
    prior_attempt_count <- length(attempts)
    if (
      !is.null(prior) &&
        (!identical(prior$result$outcome, "prepared") ||
          !source_preparation_library_has_package(
            build_library,
            package,
            version
          ))
    ) {
      installation <- preparation_gate_install_binary_artifact(
        package,
        version,
        prior$binary_artifact,
        prior$binary_path,
        context,
        build_library,
        timeout_seconds,
        verbose = verbose
      )
      attempts <- preparation_gate_append_attempts(
        attempts,
        list(installation)
      )
      if (!identical(installation$outcome, "success")) {
        prior$attempts[[2L]] <- installation
        prior$result <- source_preparation_result(
          package,
          version,
          if (identical(installation$outcome, "timeout")) {
            "timeout"
          } else {
            "installation-failure"
          },
          prior$binary_artifact,
          installation
        )
        source_preparations[[package]] <- prior
        results[[package]] <- prior$result
        save_progress()
        next
      }
      if (!identical(prior$result$outcome, "prepared")) {
        prior$attempts[[2L]] <- installation
        prior$result <- source_preparation_result(
          package,
          version,
          "prepared",
          prior$binary_artifact,
          prior$attempts[[1L]]
        )
      }
    }
    if (is.null(prior)) {
      revdep_progress(
        verbose,
        "Building and installing: %s %s.",
        package,
        version
      )
    } else {
      revdep_progress(
        verbose,
        "Reusing prepared binary: %s %s (cached package %d/%d).",
        package,
        version,
        match(package, cached),
        length(cached)
      )
    }
    build <- prepare_source_binary_in_context(
      package,
      context,
      source_acquisitions[[package]],
      previous = prior,
      timeout_seconds = timeout_seconds,
      verbose = verbose
    )
    preparation <- build$record
    if (identical(preparation$result$outcome, "prepared")) {
      sha <- preparation$binary_artifact$sha256
      if (is.null(prior)) {
        key <- binary_build_key(graph, package, built)
        if (!is.na(key)) {
          write_binary_receipt(
            path_plan$data_root,
            sha,
            key,
            source_acquisitions[[package]]
          )
        }
      }
      built[[package]] <- sha
    }
    attempts <- preparation_gate_append_attempts(
      attempts,
      preparation$attempts
    )
    changed <- !identical(preparation, source_preparations[[package]]) ||
      length(attempts) != prior_attempt_count ||
      !identical(preparation$result, results[[package]])
    source_preparations[[package]] <- preparation
    results[[package]] <- preparation$result
    save_progress(changed, build$scratch)
  }

  gate <- revdep_progress_phase(
    verbose,
    "Assembling preparation report",
    preparation_gate_record(
      context,
      source_acquisitions,
      source_preparations,
      attempts,
      results,
      execution_order
    )
  )
  revdep_progress_phase(
    verbose,
    "Validating completed preparation",
    validate_preparation_gate_record(
      gate,
      context,
      execution_order = execution_order
    )
  )
  gate
}

preparation_gate_record <- function(
  context,
  source_acquisitions,
  source_preparations,
  attempts,
  results,
  execution_order
) {
  if (length(source_preparations) > 0L) {
    source_preparations <- source_preparations[
      sort(names(source_preparations), method = "radix")
    ]
  }
  result_table <- do.call(rbind, unname(results))
  rownames(result_table) <- NULL
  artifacts <- preparation_gate_artifacts(
    source_acquisitions,
    source_preparations,
    result_table,
    context$binary_reuse
  )
  report <- new_preparation_report(
    context$universe,
    context$cohort,
    context$snapshot,
    context$lane,
    artifacts,
    preparation_gate_source_rows(source_acquisitions, context$source_plan),
    attempts,
    result_table
  )
  list(
    report = report,
    source_acquisitions = source_acquisitions,
    source_preparations = source_preparations,
    execution_order = execution_order
  )
}

preparation_gate_reusable_source <- function(preparation, path_plan) {
  !is.null(preparation$binary_artifact) &&
    identical(
      preparation$binary_path,
      binary_cache_artifact_path(
        preparation$binary_artifact,
        path_plan,
        basename(preparation$binary_path)
      )
    )
}

validate_preparation_gate_context <- function(
  context,
  required = context$binary_reuse$requests$package
) {
  validate_source_preparation_context_record(context)
  validate_source_acquisition_plan(
    context$source_plan,
    context$universe,
    context$cohort,
    context$snapshot,
    context$binary_reuse,
    context$lane,
    context$path_plan,
    required
  )
  r_executable <- normalize_r_executable(context$r_executable)
  if (!identical(context$r_executable, r_executable)) {
    stop(
      "Preparation R executable must be a resolved physical path.",
      call. = FALSE
    )
  }

  invisible(context)
}

preparation_dependency_order <- function(universe, snapshot) {
  setdiff(
    preparation_dependency_steps(universe, snapshot),
    universe$runner_supplied
  )
}

preparation_dependency_steps <- function(universe, snapshot) {
  requirements <- preparation_required_packages(
    derive_preparation_requirements(universe)
  )
  packages <- requirements$package
  edges <- installation_edges(
    universe,
    revdep_plan_baseline(universe$runner_supplied, snapshot)
  )
  package_edges <- edges[
    edges$from_package %in%
      packages &
      edges$dependency %in% packages &
      edges$from_package != edges$dependency,
    ,
    drop = FALSE
  ]
  ordinary_order <- preparation_topological_order(packages, package_edges)
  runner_supplied <- universe$runner_supplied
  nodes <- c(packages, runner_supplied)
  edges <- edges[
    edges$from_package %in%
      nodes &
      edges$dependency %in% nodes &
      edges$from_package != edges$dependency,
    ,
    drop = FALSE
  ]
  priority <- stats::setNames(seq_along(ordinary_order), ordinary_order)
  priority[[runner_supplied]] <- 0L
  preparation_topological_order(nodes, edges, priority)
}

preparation_topological_order <- function(packages, edges, priority = NULL) {
  # Ordinary order consumes a whole ready layer. Inserting the released
  # subject instead consumes one ready node at a time in that original order.
  parents <- match(edges$from_package, packages)
  children <- match(edges$dependency, packages)
  users <- split(parents, factor(children, levels = seq_along(packages)))
  pending <- tabulate(parents, nbins = length(packages))
  ready <- which(pending == 0L)
  completed <- integer(length(packages))
  count <- 0L
  while (length(ready)) {
    if (is.null(priority)) {
      batch <- ready[order(packages[ready], method = "radix")]
      ready <- integer()
    } else {
      next_index <- which.min(priority[packages[ready]])
      batch <- ready[next_index]
      ready <- ready[-next_index]
    }
    completed[count + seq_along(batch)] <- batch
    count <- count + length(batch)
    for (node in batch) {
      affected <- users[[node]]
      pending[affected] <- pending[affected] - 1L
      ready <- c(ready, affected[pending[affected] == 0L])
    }
  }
  if (count != length(packages)) {
    stop("Preparation dependency graph contains a cycle.", call. = FALSE)
  }
  packages[completed]
}

preparation_blocker_index <- function(universe) {
  edges <- preparation_required_dependency_edges(universe)
  split(edges$dependency, edges$from_package)
}

preparation_gate_blocker <- function(package, results, blockers) {
  result_packages <- names(results)
  dependencies <- as.character(blockers[[package]])
  dependencies <- sort(
    intersect(dependencies, result_packages),
    method = "radix"
  )
  unsuccessful <- dependencies[vapply(
    dependencies,
    function(dependency) {
      !identical(results[[dependency]]$outcome[[1L]], "prepared")
    },
    logical(1L)
  )]
  if (length(unsuccessful) == 0L) NA_character_ else unsuccessful[[1L]]
}

preparation_gate_unavailable_result <- function(package) {
  data.frame(
    package = package,
    version = NA_character_,
    outcome = "unavailable",
    artifact_id = NA_character_,
    evidence_attempt_id = NA_character_,
    blocking_dependency = NA_character_,
    diagnostic_excerpt = paste(
      "Package is absent from the frozen repository snapshot."
    ),
    stringsAsFactors = FALSE
  )
}

preparation_gate_pending_result <- function(package, version) {
  result <- preparation_gate_unavailable_result(package)
  result$version <- version
  result$outcome <- "pending"
  result$diagnostic_excerpt <- "Package preparation has not completed."
  result
}

preparation_gate_blocked_result <- function(package, version, blocker) {
  data.frame(
    package = package,
    version = version,
    outcome = "blocked",
    artifact_id = NA_character_,
    evidence_attempt_id = NA_character_,
    blocking_dependency = blocker,
    diagnostic_excerpt = paste("Preparation is blocked by", blocker),
    stringsAsFactors = FALSE
  )
}

preparation_gate_hit_result <- function(package, version, artifact) {
  validate_artifact_identity(artifact)
  data.frame(
    package = package,
    version = version,
    outcome = "prepared",
    artifact_id = artifact$artifact_id,
    evidence_attempt_id = NA_character_,
    blocking_dependency = NA_character_,
    diagnostic_excerpt = NA_character_,
    stringsAsFactors = FALSE
  )
}

preparation_gate_install_binary_hit <- function(
  package,
  version,
  selection,
  context,
  build_library,
  timeout_seconds,
  previous = NULL,
  verbose = FALSE
) {
  validate_cached_binary_selection(selection)
  if (
    !identical(selection$status, "selected") ||
      !identical(selection$package, package) ||
      !identical(selection$version, version) ||
      !identical(selection$lane_id, context$lane$lane_id)
  ) {
    stop("Preparation binary selection is inconsistent.", call. = FALSE)
  }
  previous_result <- if (is.null(previous)) {
    NULL
  } else {
    previous$report$results[
      previous$report$results$package == package,
      ,
      drop = FALSE
    ]
  }
  can_reuse <- !is.null(previous_result) &&
    identical(previous_result$outcome[[1L]], "prepared") &&
    identical(
      previous_result$artifact_id[[1L]],
      selection$artifact$artifact_id
    ) &&
    preparation_gate_has_successful_hit_install(
      previous$report,
      selection,
      context
    )
  if (
    can_reuse &&
      source_preparation_library_has_package(build_library, package, version)
  ) {
    return(list(
      result = preparation_gate_hit_result(
        package,
        version,
        selection$artifact
      ),
      attempts = list()
    ))
  }

  attempt <- preparation_gate_install_binary_artifact(
    package,
    version,
    selection$artifact,
    preparation_gate_hit_cache_path(selection, context),
    context,
    build_library,
    timeout_seconds,
    verbose = verbose
  )

  result <- if (identical(attempt$outcome, "success")) {
    preparation_gate_hit_result(package, version, selection$artifact)
  } else {
    outcome <- if (identical(attempt$outcome, "timeout")) {
      "timeout"
    } else {
      "installation-failure"
    }
    source_preparation_result(
      package,
      version,
      outcome,
      selection$artifact,
      attempt
    )
  }
  list(result = result, attempts = list(attempt))
}

preparation_gate_install_binary_artifact <- function(
  package,
  version,
  artifact,
  source_path,
  context,
  build_library,
  timeout_seconds,
  verbose = FALSE
) {
  source_path <- normalize_artifact_path(source_path, context$path_plan)
  source_before <- artifact_file_snapshot(source_path)
  validate_package_archive(source_path, artifact, basename(source_path))
  attempt_root <- source_preparation_attempt_directory(
    context$path_plan,
    package,
    version
  )
  installation_library <- source_preparation_install_library(attempt_root)
  logs <- source_preparation_log_paths(attempt_root, "install")
  arguments <- c(
    "CMD",
    "INSTALL",
    "--use-vanilla",
    paste0("--library=", installation_library),
    source_path
  )
  process <- with_source_preparation_libraries(
    c(installation_library, build_library),
    run_source_preparation_process(
      context$r_executable,
      arguments,
      attempt_root,
      logs$stdout,
      logs$stderr,
      timeout_seconds,
      verbose = verbose
    )
  )
  attempt <- source_preparation_attempt_from_process(
    package,
    version,
    "install",
    process,
    logs,
    context$path_plan
  )
  validate_artifact_file_unchanged(source_path, source_before)
  if (identical(attempt$outcome, "success")) {
    publish_preparation_installation(
      installation_library,
      build_library,
      package,
      version
    )
  }
  attempt
}

preparation_gate_source_rows <- function(acquisitions, source_plan) {
  if (length(acquisitions) == 0L) {
    values <- stats::setNames(
      replicate(
        length(preparation_source_fields()),
        character(),
        simplify = FALSE
      ),
      preparation_source_fields()
    )
    return(as.data.frame(
      values,
      stringsAsFactors = FALSE,
      optional = TRUE
    ))
  }
  rows <- lapply(names(acquisitions), function(package) {
    acquisition <- acquisitions[[package]]
    source <- source_acquisition_planned_row(source_plan, package)
    data.frame(
      package = package,
      version = acquisition$version,
      source_origin = "repository",
      source_url = acquisition$source_url,
      sha256 = acquisition$artifact$sha256,
      artifact_id = acquisition$artifact$artifact_id,
      needs_compilation = source$needs_compilation[[1L]],
      system_requirements = source$system_requirements[[1L]],
      stringsAsFactors = FALSE
    )
  })
  sources <- do.call(rbind, rows)
  rownames(sources) <- NULL
  sources[order(sources$package, method = "radix"), , drop = FALSE]
}

preparation_gate_artifacts <- function(
  acquisitions,
  preparations,
  results,
  binary_reuse
) {
  artifacts <- lapply(acquisitions, `[[`, "artifact")
  for (row in seq_len(nrow(results))) {
    artifact_id <- results$artifact_id[[row]]
    if (is.na(artifact_id)) {
      next
    }
    package <- results$package[[row]]
    artifact <- if (package %in% names(preparations)) {
      preparations[[package]]$binary_artifact
    } else {
      binary_reuse$selections[[package]]$artifact
    }
    if (is.null(artifact) || !identical(artifact$artifact_id, artifact_id)) {
      stop("Preparation gate binary evidence is inconsistent.", call. = FALSE)
    }
    artifacts[[length(artifacts) + 1L]] <- artifact
  }
  ids <- vapply(artifacts, `[[`, character(1L), "artifact_id")
  artifacts[!duplicated(ids)]
}

preparation_gate_attempt_records <- function(attempts) {
  lapply(seq_len(nrow(attempts)), function(row) {
    attempt <- structure(
      as.list(attempts[row, , drop = FALSE]),
      class = "revdeprunner_preparation_attempt"
    )
    validate_preparation_attempt(attempt)
    attempt
  })
}

preparation_gate_append_attempts <- function(attempts, additions) {
  existing <- vapply(attempts, `[[`, character(1L), "attempt_id")
  for (attempt in additions) {
    if (!attempt$attempt_id %in% existing) {
      attempts[[length(attempts) + 1L]] <- attempt
      existing <- c(existing, attempt$attempt_id)
    }
  }
  attempts
}

# Always check the complete saved report. Live files are needed only for the
# packages this comparison can use, including dependencies of both subjects.
validate_preparation_gate <- function(
  gate,
  context,
  required = gate$report$results$package
) {
  validate_preparation_gate_context(context, required)
  validate_preparation_gate_record(gate, context, required = required)
}

validate_preparation_gate_record <- function(
  gate,
  context,
  require_hit_install_attempts = TRUE,
  execution_order = preparation_dependency_order(
    context$universe,
    context$snapshot
  ),
  required = execution_order
) {
  validate_source_preparation_context_record(context)
  if (
    !is.logical(require_hit_install_attempts) ||
      length(require_hit_install_attempts) != 1L ||
      is.na(require_hit_install_attempts)
  ) {
    stop("Hit-install validation policy is invalid.", call. = FALSE)
  }
  fields <- c(
    "report",
    "source_acquisitions",
    "source_preparations",
    "execution_order"
  )
  if (!is.list(gate) || !identical(names(gate), fields)) {
    stop("Preparation gate has an invalid structure.", call. = FALSE)
  }
  validate_preparation_report_in_context(
    gate$report,
    context$universe,
    context$cohort,
    context$snapshot,
    context$lane
  )
  if (!identical(gate$execution_order, execution_order)) {
    stop("Preparation gate execution order is inconsistent.", call. = FALSE)
  }

  source_packages <- context$source_plan$sources$package[
    context$source_plan$sources$build_required == "true"
  ]
  if (
    !is.list(gate$source_acquisitions) ||
      !identical(names(gate$source_acquisitions), source_packages)
  ) {
    stop("Preparation gate source acquisitions are incomplete.", call. = FALSE)
  }
  for (package in intersect(source_packages, required)) {
    acquisition <- gate$source_acquisitions[[package]]
    validate_source_acquisition_record(
      acquisition,
      context$source_plan,
      context$path_plan
    )
  }
  expected_sources <- preparation_gate_source_rows(
    gate$source_acquisitions,
    context$source_plan
  )
  if (!identical(gate$report$sources, expected_sources)) {
    stop("Preparation gate source evidence is inconsistent.", call. = FALSE)
  }

  preparations <- gate$source_preparations
  preparation_names <- names(preparations)
  if (is.null(preparation_names)) {
    preparation_names <- character()
  }
  if (
    !is.list(preparations) ||
      anyNA(preparation_names) ||
      any(!nzchar(preparation_names)) ||
      anyDuplicated(preparation_names) ||
      !identical(
        preparation_names,
        sort(preparation_names, method = "radix")
      )
  ) {
    stop("Preparation gate source preparations are invalid.", call. = FALSE)
  }
  for (package in intersect(preparation_names, required)) {
    validate_source_preparation_record(preparations[[package]], context)
  }
  attempts <- preparation_gate_attempt_records(gate$report$attempts)
  validate_source_preparation_logs(attempts, context$path_plan)

  expected_preparations <- character()
  requirements <- preparation_required_packages(
    context$source_plan$requirements
  )
  for (package in execution_order) {
    version <- requirements$version[requirements$package == package]
    observed <- gate$report$results[
      gate$report$results$package == package,
      ,
      drop = FALSE
    ]
    rownames(observed) <- NULL
    load_failure <- preparation_gate_load_failure(gate$report, observed)
    if (identical(observed$outcome, "pending")) {
      expected <- preparation_gate_pending_result(package, version)
    } else if (is.na(version)) {
      expected <- preparation_gate_unavailable_result(package)
    } else if (identical(observed$outcome, "blocked")) {
      # The report already checks the blocker and dependency edge. Historical
      # prepared artifacts can survive a dependency's failed reconstruction.
      expected <- preparation_gate_blocked_result(
        package,
        version,
        observed$blocking_dependency
      )
    } else {
      selection <- context$binary_reuse$selections[[package]]
      if (identical(selection$status, "selected")) {
        expected <- preparation_gate_expected_hit_result(
          gate$report,
          package,
          version,
          selection,
          context,
          require_hit_install_attempts
        )
      } else {
        expected_preparations <- c(expected_preparations, package)
        if (!package %in% preparation_names) {
          stop(
            "Preparation gate is missing an eligible source preparation.",
            call. = FALSE
          )
        }
        expected <- preparations[[package]]$result
      }
    }
    if (!is.null(load_failure)) {
      if (
        !identical(expected$outcome, "prepared") ||
          !identical(expected$artifact_id, observed$artifact_id)
      ) {
        stop(
          "Loadability evidence does not belong to a prepared binary.",
          call. = FALSE
        )
      }
      expected <- observed
    }
    if (!identical(observed, expected)) {
      stop("Preparation gate package result is inconsistent.", call. = FALSE)
    }
  }
  expected_preparations <- sort(expected_preparations, method = "radix")
  if (!identical(preparation_names, expected_preparations)) {
    stop(
      "Preparation gate source preparations are inconsistent.",
      call. = FALSE
    )
  }
  preparation_attempt_ids <- unlist(lapply(preparations, function(preparation) {
    vapply(preparation$attempts, `[[`, character(1L), "attempt_id")
  }))
  if (!all(preparation_attempt_ids %in% gate$report$attempts$attempt_id)) {
    stop("Preparation gate attempt history is incomplete.", call. = FALSE)
  }

  artifacts <- preparation_gate_artifacts(
    gate$source_acquisitions,
    preparations,
    gate$report$results,
    context$binary_reuse
  )
  expected_artifacts <- normalize_preparation_artifacts(
    artifacts,
    context$lane
  )
  if (!identical(gate$report$artifacts, expected_artifacts)) {
    stop("Preparation gate artifact evidence is inconsistent.", call. = FALSE)
  }

  invisible(gate)
}

preparation_gate_expected_hit_result <- function(
  report,
  package,
  version,
  selection,
  context,
  require_hit_install_attempts
) {
  observed <- report$results[
    report$results$package == package,
    ,
    drop = FALSE
  ]
  rownames(observed) <- NULL
  if (!is.null(preparation_gate_load_failure(report, observed))) {
    observed$outcome <- "prepared"
  }
  if (identical(observed$outcome[[1L]], "prepared")) {
    if (
      require_hit_install_attempts &&
        !preparation_gate_has_successful_hit_install(
          report,
          selection,
          context
        )
    ) {
      stop(
        "Prepared binary hit lacks a successful binary-hit install attempt.",
        call. = FALSE
      )
    }
    return(preparation_gate_hit_result(package, version, selection$artifact))
  }
  if (
    !observed$outcome[[1L]] %in% c("installation-failure", "timeout") ||
      !identical(
        observed$artifact_id[[1L]],
        selection$artifact$artifact_id
      )
  ) {
    stop("Preparation gate binary-hit result is inconsistent.", call. = FALSE)
  }
  attempt <- report$attempts[
    report$attempts$attempt_id == observed$evidence_attempt_id[[1L]],
    ,
    drop = FALSE
  ]
  if (nrow(attempt) != 1L || !identical(attempt$stage[[1L]], "install")) {
    stop("Preparation gate binary-hit attempt is inconsistent.", call. = FALSE)
  }
  observed
}

preparation_gate_has_successful_hit_install <- function(
  report,
  selection,
  context
) {
  build_library <- file.path(
    runtime_role_path(context$path_plan, "run"),
    "build-library"
  )
  attempt_libraries <- file.path(
    runtime_role_path(context$path_plan, "run"),
    dirname(report$attempts$stdout_path),
    "installation-library"
  )
  cache_path <- context$binary_reuse$cache_paths[[selection$package]]
  matching_command <- vapply(
    seq_len(nrow(report$attempts)),
    function(row) {
      any(vapply(
        c(build_library, attempt_libraries[[row]]),
        function(library) {
          command <- render_source_preparation_command(
            "CMD",
            c(
              "INSTALL",
              "--use-vanilla",
              paste0("--library=", library),
              cache_path
            )
          )
          endsWith(report$attempts$command[[row]], command)
        },
        logical(1L)
      ))
    },
    logical(1L)
  )
  matching <- report$attempts$package == selection$package &
    report$attempts$version == selection$version &
    report$attempts$stage == "install" &
    report$attempts$outcome == "success" &
    matching_command
  any(matching)
}

prepared_binary <- function(package, gate, context) {
  prepared <- gate$source_preparations[[package]]
  if (!is.null(prepared)) {
    return(list(
      artifact = prepared$binary_artifact,
      path = prepared$binary_path
    ))
  }
  selection <- context$binary_reuse$selections[[package]]
  if (!identical(selection$status, "selected")) {
    stop("Prepared binary is unavailable for ", package, ".", call. = FALSE)
  }
  list(
    artifact = selection$artifact,
    path = preparation_gate_hit_cache_path(selection, context)
  )
}

preparation_gate_hit_cache_path <- function(selection, context) {
  cache_path <- context$binary_reuse$cache_paths[[selection$package]]
  validate_binary_cache_artifact(
    cache_path,
    selection$artifact,
    context$path_plan
  )
  cache_path
}

preparation_gate_load_failure <- function(report, result) {
  if (!result$outcome %in% c("load-failure", "timeout")) {
    return(NULL)
  }
  attempt <- report$attempts[
    report$attempts$attempt_id == result$evidence_attempt_id,
    ,
    drop = FALSE
  ]
  if (nrow(attempt) == 1L && identical(attempt$stage, "load")) {
    return(preparation_gate_attempt_records(attempt)[[1L]])
  }
  NULL
}

installation_edges <- function(discovered, baseline) {
  edges <- preparation_required_dependency_edges(discovered)
  # Preparation installs the release. Candidate-only requirements are for check.
  dependencies <- unlist(lapply(
    stock_runner_recursive_fields(),
    function(field) {
      parse_stock_dependency_field(baseline[[field]][[1L]], field)
    }
  ))
  edges <- edges[
    edges$from_package != baseline$Package[[1L]] |
      edges$dependency %in% dependencies,
    c("from_package", "dependency"),
    drop = FALSE
  ]
  unique(edges[edges$from_package != edges$dependency, , drop = FALSE])
}
