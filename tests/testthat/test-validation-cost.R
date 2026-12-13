# These tests guard measured validation costs. Spies delegate to real validators;
# corruption rejection and workflow outcomes are covered by the behavior tests.

test_that("unchanged cache reuse skips checkpoints but restored packages are saved", {
  fixture <- make_revdep_run_fixture()$fixture
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  context <- source_preparation_context(fixture)
  saved <- list()
  run <- function(previous = NULL) {
    do.call(
      revdeprunner:::prepare_dependency_universe,
      c(
        context,
        list(
          baseline_source = fixture$baseline_source,
          previous = previous,
          checkpoint = function(gate) saved[[length(saved) + 1L]] <<- gate
        )
      )
    )
  }
  initial <- run()
  expect_true(all(initial$report$results$outcome == "prepared"))
  expect_gt(length(saved), 0L)
  saved <- list()
  resumed <- run(initial)
  expect_length(saved, 0L)
  expect_identical(resumed, initial)

  library <- revdeprunner:::source_preparation_build_library(context$path_plan)
  unlink(file.path(library, "BuildPkg"), recursive = TRUE)
  restored <- run(resumed)
  expect_gt(length(saved), 0L)
  expect_identical(tail(saved, 1L)[[1L]]$report, restored$report)
  expect_true(file.exists(file.path(library, "BuildPkg", "DESCRIPTION")))
  expect_true(all(restored$report$results$outcome == "prepared"))
})

test_that("preparation bounds full-plan and context validation across resume", {
  skip_if_not(unname(Sys.info()[["sysname"]]) %in% c("Linux", "Darwin"))
  local <- make_revdep_run_fixture()
  on.exit(unlink(local$fixture$root, recursive = TRUE), add = TRUE)
  runtime <- file.path(local$fixture$root, "validation-cost-runtime")
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(runtime, "data"),
    REVDEP_RUNNER_RUNS = file.path(runtime, "runs"),
    CRANCACHE_DIR = file.path(runtime, "missing-crancache")
  ))
  plan_validations <- 0L
  context_admissions <- 0L
  normalizations <- discoveries <- orders <- 0L
  normalize <- revdeprunner:::normalize_snapshot_packages
  discover <- revdeprunner:::discover_dependency_universe
  steps <- revdeprunner:::preparation_dependency_steps
  validate_plan <- revdeprunner:::validate_public_revdep_plan
  validate_context <- revdeprunner:::validate_preparation_gate_context
  local_mocked_bindings(
    revdep_plan_package_database = function(repos) local$database,
    revdep_plan_cran_database = function() NULL,
    normalize_snapshot_packages = function(...) {
      normalizations <<- normalizations + 1L
      normalize(...)
    },
    discover_dependency_universe = function(...) {
      discoveries <<- discoveries + 1L
      discover(...)
    },
    preparation_dependency_steps = function(...) {
      orders <<- orders + 1L
      steps(...)
    },
    validate_public_revdep_plan = function(plan) {
      plan_validations <<- plan_validations + 1L
      validate_plan(plan)
    },
    validate_preparation_gate_context = function(context) {
      context_admissions <<- context_admissions + 1L
      validate_context(context)
    },
    .package = "revdeprunner"
  )

  prepared <- revdep_prepare(local$fixture$paths[[1L]], repos = local$bases)
  expect_identical(prepared$summary$state, "ready")
  expect_lte(plan_validations, 1L)
  expect_lte(context_admissions, 1L)
  expect_lte(normalizations, 3L)
  expect_lte(discoveries, 2L)
  expect_identical(orders, 1L)
  normalizations <- discoveries <- orders <- 0L

  plan_validations <- 0L
  context_admissions <- 0L
  resumed <- revdep_prepare(local$fixture$paths[[1L]], repos = local$bases)
  expect_identical(resumed$evidence$checkpoint, prepared$evidence$checkpoint)
  expect_identical(plan_validations, 0L)
  expect_lte(context_admissions, 1L)
  expect_lte(normalizations, 3L)
  expect_lte(discoveries, 2L)
  expect_identical(orders, 1L)
  normalizations <- discoveries <- orders <- 0L

  plan_validations <- 0L
  context_admissions <- 0L
  supplied <- revdep_prepare(prepared$plan)
  expect_identical(supplied$summary$state, "ready")
  expect_lte(plan_validations, 1L)
  expect_lte(context_admissions, 1L)
  expect_lte(normalizations, 3L)
  expect_lte(discoveries, 2L)
  expect_identical(orders, 1L)
})

test_that("the gate bounds complete source-plan validation", {
  fixture <- make_source_preparation_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  real_validator <- revdeprunner:::validate_source_acquisition_plan
  validation_calls <- 0L
  testthat::local_mocked_bindings(
    validate_source_acquisition_plan = function(...) {
      validation_calls <<- validation_calls + 1L
      real_validator(...)
    },
    .package = "revdeprunner"
  )

  gate <- do.call(
    revdeprunner:::prepare_dependency_universe,
    c(
      source_preparation_context(fixture),
      list(baseline_source = fixture$baseline_source)
    )
  )

  expect_s3_class(gate$report, "revdeprunner_preparation_report")
  expect_lte(validation_calls, 1L)
})

test_that("stock admission avoids repeating deep validation and runtime probes", {
  skip_if_not(unname(Sys.info()[["sysname"]]) %in% c("Linux", "Darwin"))
  skip_if_stock_tools_unavailable()
  fixture <- make_stock_repository_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  context <- source_preparation_context(fixture)
  validate_initialization <- revdeprunner:::validate_stock_revdepcheck_initialization
  validation_modes <- logical()
  local_mocked_bindings(
    validate_stock_revdepcheck_initialization = function(
      initialization,
      context,
      require_pre_worker = TRUE
    ) {
      validation_modes <<- c(validation_modes, require_pre_worker)
      validate_initialization(initialization, context, require_pre_worker)
    },
    .package = "revdeprunner"
  )
  initialization <- revdeprunner:::initialize_stock_revdepcheck(
    fixture$gate,
    context,
    fixture$baseline,
    exclude_targets = "FilePkg"
  )
  expect_length(validation_modes, 0L)

  expect_invisible(testthat::with_mocked_bindings(
    revdeprunner:::validate_stock_revdepcheck_initialization(
      initialization,
      context
    ),
    validate_preparation_gate = function(...) {
      stop("deep gate validation was repeated", call. = FALSE)
    },
    validate_preparation_report = function(...) {
      stop("deep report validation was repeated", call. = FALSE)
    },
    validate_baseline_source = function(...) {
      stop("deep baseline validation was repeated", call. = FALSE)
    },
    observe_stock_runtime = function(...) {
      stop("stock runtime probe was repeated", call. = FALSE)
    },
    .package = "revdeprunner"
  ))

  validation_modes <- logical()
  result <- revdeprunner:::run_stock_revdepcheck(
    initialization,
    context,
    worker_timeout_seconds = 60L,
    process_timeout_seconds = 300L
  )
  expect_identical(result$state, "success")
  # Check staged archives once at handoff, including when resuming a workspace.
  expect_identical(validation_modes, FALSE)
})
