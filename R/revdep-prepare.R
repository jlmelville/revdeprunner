#' Prepare reverse dependencies
#'
#' Freeze and prepare the packages needed for a reverse-dependency comparison.
#' Preparation stops before any old/new checks begin. If a package cannot be
#' prepared, the call returns normally with actionable entries in `problems`.
#' Repeat the same call after resolving external prerequisites to resume the
#' frozen preparation.
#'
#' @param package A development package checkout or an existing
#'   [revdep_plan()] object.
#' @inheritParams revdep_plan
#' @param timeout_seconds Positive whole seconds allowed for each preparation
#'   subprocess (building, installing, or checking loadability). Increasing this
#'   budget retains compatible completed preparation. Defaults to 1800.
#' @param verbose Show phase, package, and completion progress. Defaults to `FALSE`.
#'
#' @return A `revdep_prepared` object with `summary`, `problems`, `plan`,
#'   `evidence`, and `timings`. Raw preparation log paths are retained in
#'   `problems` and the
#'   complete private preparation report is available as advanced evidence.
#'   `evidence$report` is `NULL` if setup failed before a package report was saved.
#'   `timings` has one row per preparation requirement, with `package`, `role`
#'   (`target` or `dependency`), `build_attempts`, `build_seconds`,
#'   `install_seconds`, `load_seconds`, and `latest_successful_build_seconds`.
#'   Durations sum unique recorded subprocess attempts, including failures,
#'   cumulatively across resumes. Stages without recorded attempts contribute zero;
#'   the latest successful build is `NA` if none was recorded, including binary
#'   reuse without source building. The table is empty before a report exists.
#'   These measurements exclude downloads, validation, and released-subject
#'   setup; they are neither current-call wall time nor a comparison ETA.
#'   Printing the object or using `verbose = TRUE` shows a compact timing summary.
#'
#' @details
#' The durable data directory defaults to
#' `tools::R_user_dir("revdeprunner", "data")`, and disposable run state
#' defaults to `tools::R_user_dir("revdeprunner", "cache")`. Set
#' `REVDEP_RUNNER_DATA` or `REVDEP_RUNNER_RUNS` to override them. Supplying a
#' plan freezes its selected targets; planning arguments cannot also be
#' supplied. A checkout call reuses its first matching frozen plan. Create and
#' pass a new [revdep_plan()] when a refreshed repository snapshot is wanted.
#' Repository-unavailable `Suggests` remain visible in the plan but do not
#' block preparation, matching stock checks with forced Suggests disabled.
#' Available suggestions are prepared; failures remain checking prerequisites
#' without blocking installation of their suggestors. Candidate hard dependency
#' declarations and constraints must still match the plan.
#'
#' Preparation needs at least one selected target. Only one preparation
#' or comparison may write to a given workspace at a time. Keep both
#' storage settings stable when resuming. Set a new data root to start a
#' separate preparation. Recreate older plans with [revdep_plan()].
#'
#' Successful binaries and package checkpoints survive removal of working
#' libraries and historical logs. Readiness includes a fresh-process namespace
#' load check in the current environment; this does not exercise every compiled
#' function or detect every system change.
#'
#' This workflow supports Linux and macOS. Missing dependencies are built from
#' source, so compilers and package-specific system libraries must be available.
#' On macOS, use Apple's Command Line Tools and a Fortran compiler compatible
#' with your R installation when required. Both source-type R (such as Homebrew)
#' and native macOS binary repository layouts are supported.
#' It installs trusted package code in
#' isolated libraries but is not an operating-system security sandbox.
#'
#' @examples
#' \dontrun{
#' prepared <- revdep_prepare("/path/to/package", verbose = TRUE)
#' prepared$problems
#'
#' plan <- revdep_plan(
#'   "/path/to/package",
#'   recursive = TRUE,
#'   max_recursive = 20
#' )
#' prepared <- revdep_prepare(plan)
#' }
#' @export
revdep_prepare <- function(
  package,
  recursive = FALSE,
  max_recursive = NULL,
  sample_seed = NULL,
  cache = NULL,
  repos = NULL,
  timeout_seconds = 1800L,
  verbose = FALSE,
  recursive_packages = NULL,
  target_repos = NULL
) {
  require_supported_revdep_runner()
  verbose <- revdep_verbose(verbose)
  revdep_progress(verbose, "Planning preparation.")
  timeout_seconds <- revdep_execution_timeout(
    timeout_seconds,
    "timeout_seconds"
  )
  supplied_plan <- inherits(package, "revdep_plan")
  if (
    supplied_plan &&
      (!missing(recursive) ||
        !missing(max_recursive) ||
        !missing(sample_seed) ||
        !missing(recursive_packages) ||
        !missing(cache) ||
        !missing(target_repos) ||
        !missing(repos))
  ) {
    stop(
      "A supplied `revdep_plan` cannot be combined with planning arguments.",
      call. = FALSE
    )
  }
  if (supplied_plan) {
    plan <- revdep_progress_phase(
      verbose,
      "Validating supplied plan",
      validate_public_revdep_plan(package)
    )
  }
  storage <- revdep_runtime_storage()
  if (verbose) {
    tools_status <- tryCatch(
      {
        require_stock_adapter_tools()
        "Pinned comparison tools available."
      },
      error = conditionMessage
    )
    revdep_progress(TRUE, "%s", tools_status)
    if (grepl(" ", storage$runs, fixed = TRUE)) {
      revdep_progress(
        TRUE,
        "Use a REVDEP_RUNNER_RUNS path without spaces for comparison: %s",
        storage$runs
      )
    }
  }

  request <- if (supplied_plan) {
    revdep_prepare_plan_request(plan, storage)
  } else {
    revdep_prepare_checkout_request(
      package,
      recursive,
      max_recursive,
      sample_seed,
      recursive_packages,
      cache,
      repos,
      storage,
      target_repos
    )
  }

  lock <- lock_revdep_workspace(request$checkpoint)
  on.exit(filelock::unlock(lock), add = TRUE)
  if (file.exists(request$checkpoint)) {
    state <- revdep_progress_phase(verbose, "Reading saved preparation", {
      value <- read_revdep_checkpoint(request$checkpoint, "preparation")
      validate_revdep_prepare_state(value, request$id)
      validate_revdep_storage(value$context$path_plan, storage)
      value
    })
  } else {
    if (!supplied_plan) {
      plan <- revdep_progress_phase(
        verbose,
        "Discovering reverse dependencies",
        revdep_plan(
          request$package_root,
          recursive = recursive,
          max_recursive = max_recursive,
          sample_seed = sample_seed,
          recursive_packages = recursive_packages,
          cache = cache,
          target_repos = target_repos,
          repos = request$repositories
        )
      )
    }
    if (!nrow(attr(plan, "selected_targets"))) {
      stop(
        "No reverse dependencies selected. Check target_repos and rerun revdep_plan().",
        call. = FALSE
      )
    }
    context <- revdep_progress_phase(
      verbose,
      "Resolving preparation context",
      revdep_prepare_context(plan, request, storage)
    )
    state <- list(
      version = "revdeprunner-prepare-state/v6",
      request_id = request$id,
      plan = plan,
      context = context,
      baseline = NULL,
      gate = NULL,
      problem = NULL
    )
    write_revdep_checkpoint(state, request$checkpoint)
  }

  state <- admit_revdep_preparation_environment(state)
  validate_revdep_candidate_requirements(state)
  state["problem"] <- list(NULL)
  tryCatch(
    {
      if (is.null(state$baseline)) {
        state$baseline <- acquire_revdep_baseline(
          state$context$cohort,
          state$context$snapshot,
          storage$data,
          state$context$path_plan
        )
        write_revdep_checkpoint(state, request$checkpoint)
      }
      gate <- do.call(
        prepare_dependency_universe,
        c(
          state$context,
          list(
            baseline_source = state$baseline$path,
            previous = state$gate,
            timeout_seconds = timeout_seconds,
            verbose = verbose,
            checkpoint = function(gate) {
              state$gate <<- gate
              write_revdep_checkpoint(state, request$checkpoint)
            }
          )
        )
      )
      state$gate <- check_preparation_loadability(
        gate,
        state$context,
        timeout_seconds,
        verbose = verbose,
        checkpoint = function(gate) {
          state$gate <<- gate
          write_revdep_checkpoint(state, request$checkpoint)
        }
      )
    },
    revdeprunner_preparation_failure = function(error) {
      state$problem <<- error$problem
    }
  )
  write_revdep_checkpoint(state, request$checkpoint)
  prepared <- new_revdep_prepared(state, request$checkpoint)
  if (verbose) {
    for (line in revdep_preparation_timing_lines(prepared$timings)) {
      message(line)
    }
  }
  revdep_progress(
    verbose,
    if (nrow(prepared$problems)) {
      "Preparation incomplete: %d/%d packages ready; see prepared$problems."
    } else {
      "Preparation complete: %d/%d packages ready."
    },
    prepared$summary$prepared,
    prepared$summary$requirements
  )
  prepared
}

revdep_prepare_checkout_request <- function(
  package,
  recursive,
  max_recursive,
  sample_seed,
  recursive_packages,
  cache,
  repos,
  storage,
  target_repos = NULL
) {
  package_root <- normalize_runtime_anchor(package, "package")
  settings <- revdep_plan_settings(
    recursive,
    max_recursive,
    sample_seed,
    recursive_packages
  )
  repositories <- revdep_plan_repositories(repos)
  settings$target_repos <- normalize_target_repos(
    target_repos,
    repositories$bases
  )
  cache_roots <- revdep_plan_cache_roots(cache)
  identity_cache_roots <- cache_roots
  if (is.null(cache)) {
    identity_cache_roots <- setdiff(
      identity_cache_roots,
      revdep_plan_runner_cache_roots()
    )
  }
  id <- revdep_request_id(list(
    kind = "checkout",
    package_root = package_root,
    settings = settings,
    repositories = repositories$bases,
    cache_roots = identity_cache_roots,
    trust_external = !is.null(cache),
    environment = revdep_preparation_environment(),
    candidate_dependencies = read_candidate_dependencies(package_root)
  ))
  list(
    id = id,
    checkpoint = revdep_prepare_checkpoint(storage$data, id),
    package_root = package_root,
    repositories = repositories$bases
  )
}

revdep_prepare_plan_request <- function(plan, storage) {
  package_root <- attr(plan, "package_root", exact = TRUE)
  snapshot <- attr(plan, "snapshot", exact = TRUE)
  selected <- attr(plan, "selected_targets", exact = TRUE)
  cache_roots <- attr(plan, "cache_roots", exact = TRUE)
  identity <- list(
    kind = "plan",
    package_root = package_root,
    snapshot_id = snapshot$snapshot_id,
    selected_targets = selected,
    cache_roots = cache_roots,
    trust_external = attr(plan, "trust_external"),
    environment = revdep_preparation_environment(),
    candidate_dependencies = attr(plan, "candidate_dependencies", exact = TRUE)
  )
  identity$failed_indexes <- attr(plan, "failed_indexes", exact = TRUE)
  identity$target_repos <- attr(plan, "cohort", exact = TRUE)$target_repos
  id <- revdep_request_id(identity)
  list(
    id = id,
    checkpoint = revdep_prepare_checkpoint(storage$data, id),
    package_root = package_root
  )
}

revdep_prepare_context <- function(plan, request, storage) {
  snapshot <- attr(plan, "snapshot", exact = TRUE)
  cohort <- attr(plan, "cohort", exact = TRUE)
  selected <- attr(plan, "selected_targets", exact = TRUE)
  cache_roots <- attr(plan, "cache_roots", exact = TRUE)
  policy <- if (
    identical(
      selected,
      select_dependency_universe_targets(cohort, "direct")
    )
  ) {
    "direct"
  } else if (identical(selected, cohort$targets)) {
    "recursive-strong"
  } else {
    "selected"
  }
  universe <- new_dependency_universe(
    cohort,
    snapshot,
    policy,
    revdep_base_packages(),
    targets = if (policy == "selected") selected else NULL,
    candidate_dependencies = attr(plan, "candidate_dependencies", exact = TRUE),
    discovered = attr(plan, "discovered", exact = TRUE)
  )
  lane <- revdep_compatibility_lane()
  if (length(cache_roots) == 0L) {
    cache_roots <- ensure_revdep_directory(
      file.path(storage$data, "binary-cache", "empty"),
      "empty cache"
    )
  }
  run_id <- paste0(
    tolower(cohort$package),
    "-",
    substr(revdep_request_id(list("v6", storage$data, request$id)), 1L, 16L)
  )
  path_plan <- new_runtime_root_plan(
    request$package_root,
    storage$data,
    storage$runs,
    run_id,
    cache_roots
  )
  requests <- preparation_required_packages(
    derive_preparation_requirements(universe)
  )
  requests <- requests[!is.na(requests$version), , drop = FALSE]
  rownames(requests) <- NULL
  packages <- preparation_package_rows(
    snapshot$packages,
    snapshot$repositories,
    selected$package,
    cohort$target_repos
  )
  binary_reuse <- reuse_cached_binaries(
    requests,
    observe_cache_roots(cache_roots, requests),
    lane,
    path_plan,
    binary_build_graph(
      binary_source_inputs(requests, packages),
      universe,
      cohort,
      snapshot,
      lane
    ),
    attr(plan, "trust_external")
  )
  source_plan <- new_source_acquisition_plan(
    universe,
    cohort,
    snapshot,
    binary_reuse,
    lane,
    path_plan
  )
  r_executable <- normalize_r_executable(
    file.path(R.home("bin"), "R")
  )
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
  context
}
