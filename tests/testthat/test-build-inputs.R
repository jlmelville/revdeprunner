test_that("automatic reuse follows the installed dependency chain across snapshots", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "runs"),
    CRANCACHE_DIR = file.path(root, "no-crancache")
  ))
  candidate <- file.path(root, "candidate")
  dir.create(candidate)
  write_revdep_run_candidate(candidate)
  repository <- file.path(root, "repo")
  add <- function(name, imports = NA_character_, version = "1.0") {
    make_installable_source_archive(
      repository,
      name,
      version,
      "no",
      imports = imports
    )
  }
  add("SubjectPkg")
  add("HelperPkg")
  add("BridgePkg", "HelperPkg")
  add("TargetPkg", "SubjectPkg, BridgePkg")
  contrib <- file.path(repository, "src", "contrib")
  tools::write_PACKAGES(contrib, type = "source")
  repos <- c(CRAN = paste0("file://", repository))
  db <- as.data.frame(utils::available.packages(
    repos = repos,
    type = "source",
    filters = list()
  ))
  local_mocked_bindings(
    revdep_plan_package_database = function(repos) db,
    .package = "revdeprunner"
  )
  plan <- function() revdep_plan(candidate, repos = repos)
  prepared <- revdep_prepare(plan())
  expect_identical(prepared$summary$state, "ready")
  builds <- function(plan) {
    with(plan$requirements, package[action == "download-build"])
  }
  expect_length(builds(plan()), 0L)

  lane <- revdeprunner:::revdep_compatibility_lane()
  patch <- revdeprunner:::new_compatibility_lane(
    lane$r_major_minor,
    lane$r_platform,
    lane$architecture,
    lane$os_abi,
    paste0(lane$toolchain_tag, "-patch")
  )
  with_mocked_bindings(
    expect_length(builds(plan()), 0L),
    revdep_compatibility_lane = function() patch,
    .package = "revdeprunner"
  )

  # Retain the binary while removing proof of how the helper was built.
  receipts <- file.path(root, "data", "binary-cache", "receipts")
  artifacts <- prepared$evidence$report$artifacts
  sha <- with(
    artifacts,
    sha256[package == "HelperPkg" & archive_type == "binary"]
  )
  path <- file.path(receipts, paste0(sha, ".rds"))
  receipt <- readRDS(path)
  damaged <- receipt
  damaged$source <- strrep("0", 64L)
  saveRDS(damaged, path)
  expect_setequal(builds(plan()), c("HelperPkg", "BridgePkg", "TargetPkg"))
  managed <- file.path(root, "data", "binary-cache")
  for (dir in c("src/contrib", "src", "artifacts")) {
    explicit <- revdep_plan(
      candidate,
      repos = repos,
      cache = file.path(managed, dir)
    )
    expect_setequal(builds(explicit), c("HelperPkg", "BridgePkg", "TargetPkg"))
  }
  saveRDS(receipt, path)

  original <- db
  db <- revdep_run_distinct_snapshot_database(db)
  expect_length(builds(plan()), 0L)
  db <- original
  repos <- c(CRAN = paste0("file://", root, "/mirror"))
  db$Repository <- paste0(repos[[1L]], "/src/contrib")
  expect_length(builds(plan()), 0L)
  db$MD5sum[db$Package == "SubjectPkg"] <- strrep("a", 32L)
  expect_identical(builds(plan()), "TargetPkg")
  db$MD5sum <- original$MD5sum
  db$MD5sum[db$Package == "HelperPkg"] <- strrep("b", 32L)
  expect_setequal(builds(plan()), c("HelperPkg", "BridgePkg", "TargetPkg"))
  db$MD5sum[db$Package == "HelperPkg"] <- NA_character_
  expect_setequal(builds(plan()), c("HelperPkg", "BridgePkg", "TargetPkg"))
  db$MD5sum <- original$MD5sum
  db$Version[db$Package == "HelperPkg"] <- "1.1"
  changed <- plan()
  expect_setequal(builds(changed), c("HelperPkg", "BridgePkg", "TargetPkg"))

  # Stop before any download. Inspect the actual selection admitted by prepare.
  local_mocked_bindings(
    acquire_revdep_baseline = function(...) stop("reached baseline"),
    .package = "revdeprunner"
  )
  expect_error(revdep_prepare(changed), "reached baseline")
  checkpoints <- list.files(
    file.path(root, "data", "checkpoints"),
    pattern = "[.]rds$",
    full.names = TRUE
  )
  state <- readRDS(checkpoints[
    basename(checkpoints) != basename(prepared$evidence$checkpoint)
  ])
  expect_true(all(state$context$source_plan$sources$build_required == "true"))
})
