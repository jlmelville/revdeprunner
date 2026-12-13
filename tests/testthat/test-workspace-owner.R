test_that("a busy workspace rejects both operations until its writer exits", {
  skip_if_not_installed("callr")
  root <- withr::local_tempdir()
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "runs")
  ))
  candidate <- file.path(root, "candidate")
  dir.create(candidate)
  write_revdep_run_candidate(candidate)
  db <- revdep_run_fixture_database()
  repos <- sub("/src/contrib$", "", source_acquisition_fixture_repositories())
  local_mocked_bindings(
    revdep_plan_package_database = function(repos) db,
    revdep_plan_cran_database = function() NULL,
    acquire_revdep_baseline = function(...) stop("baseline reached"),
    .package = "revdeprunner"
  )
  plan <- revdep_plan(candidate, repos = repos, cache = character())
  expect_error(revdep_prepare(plan), "baseline reached")
  checkpoint <- list.files(
    file.path(root, "data", "checkpoints"),
    pattern = "[.]rds$",
    full.names = TRUE
  )
  state <- readRDS(checkpoint)
  # The lock must precede even an incomplete-checkpoint read.
  prepared <- revdeprunner:::new_revdep_prepared(state, checkpoint)
  ready <- file.path(root, "ready")
  process <- callr::r_bg(
    function(path, ready) {
      lock <- filelock::lock(paste0(path, ".lock"), timeout = 0)
      stopifnot(!is.null(lock))
      file.create(ready)
      Sys.sleep(30)
    },
    args = list(checkpoint, ready)
  )
  on.exit(if (process$is_alive()) process$kill(), add = TRUE)
  recovery_wait(process, function() file.exists(ready))
  expect_error(revdep_prepare(plan), "Another invocation")
  expect_error(revdep_check(prepared), "Another invocation")
  expect_error(
    revdep_check(prepared, retry_targets = "BuildPkg"),
    "Another invocation"
  )
  expect_identical(readRDS(checkpoint), state)
  process$kill()
  process$wait(timeout = 5000L)
  expect_error(revdep_prepare(plan), "baseline reached")
  withr::with_envvar(c(REVDEP_RUNNER_RUNS = file.path(root, "other-runs")), {
    expect_error(revdep_prepare(plan), "Saved runs root.*other-runs")
    expect_error(revdep_check(prepared), "Saved runs root.*other-runs")
  })
  withr::local_envvar(c(REVDEP_RUNNER_DATA = file.path(root, "other-data")))
  expect_error(revdep_prepare(plan), "baseline reached")
  other <- readRDS(file.path(
    root,
    "other-data",
    "checkpoints",
    basename(checkpoint)
  ))
  expect_false(identical(
    state$context$path_plan$run_id,
    other$context$path_plan$run_id
  ))
})
