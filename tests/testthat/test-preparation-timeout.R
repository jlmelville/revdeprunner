test_that("preparation records a timeout and stops the worker and child without a process list", {
  root <- withr::local_tempdir()
  candidate <- file.path(root, "candidate")
  dir.create(candidate)
  write_revdep_run_candidate(candidate)
  repository <- file.path(root, "repository")
  make_installable_source_archive(repository, "SubjectPkg", "0.1", "no")
  child <- 'echo "$PPID $$" > "$REVDEP_TEST_TIMEOUT_PIDS"; exec sleep 15'
  make_installable_source_archive(
    repository,
    "TimeoutPkg",
    "1.0.0",
    "no",
    imports = "SubjectPkg",
    on_load = c(
      ".onLoad <- function(libname, pkgname) {",
      "  if (nzchar(Sys.getenv('REVDEP_TEST_TIMEOUT_PIDS'))) {",
      paste0("    system(", deparse(child), ")"),
      "  }",
      "}"
    )
  )
  tools::write_PACKAGES(
    file.path(repository, "src", "contrib"),
    type = "source"
  )
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "runs"),
    REVDEP_TEST_TIMEOUT_PIDS = NA_character_
  ))
  local_mocked_bindings(
    revdep_plan_cran_database = function() NULL,
    .package = "revdeprunner"
  )
  plan <- revdep_plan(
    candidate,
    repos = c(CRAN = paste0("file://", repository)),
    cache = character()
  )
  # Build first so only the fresh namespace load runs on the short budget.
  expect_identical(revdep_prepare(plan)$summary$state, "ready")
  pid_file <- file.path(root, "pids")
  withr::local_envvar(c(REVDEP_TEST_TIMEOUT_PIDS = pid_file))
  local_mocked_bindings(
    ps_pids = function() {
      stop(errorCondition("Operation not permitted", class = "ps_error"))
    },
    .package = "ps"
  )
  prepared <- revdep_prepare(plan, timeout_seconds = 2L)

  pids <- scan(pid_file, integer(), quiet = TRUE)
  expect_length(unique(pids), 2L)
  expect_false(any(tools::pskill(pids, 0L)))
  expect_identical(prepared$summary$state, "preparation-incomplete")
  expect_identical(prepared$problems$package, "TimeoutPkg")
  expect_identical(prepared$problems$stage, "load")
  expect_identical(prepared$problems$outcome, "timeout")
  attempts <- readRDS(prepared$evidence$checkpoint)$gate$report$attempts
  expect_identical(
    tail(attempts$outcome[attempts$stage == "load"], 1L),
    "timeout"
  )
})
