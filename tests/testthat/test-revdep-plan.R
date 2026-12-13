revdep_plan_fixture_database <- function() {
  packages <- c(
    "mize",
    "RcppHNSW",
    "uwot",
    "rnndescent",
    "pureDep",
    "nativeDep",
    "deepOnly",
    "mizeDirect",
    "mizeDeep",
    "hnswDirect",
    "blocking",
    "bbknnR",
    "blockingDeep",
    paste0("uwotConsumer", 1:5)
  )
  database <- new.env(parent = emptyenv())
  database$data <- data.frame(
    Package = packages,
    Version = rep("1.0.0", length(packages)),
    Depends = NA_character_,
    Imports = NA_character_,
    LinkingTo = NA_character_,
    Suggests = NA_character_,
    Repository = rep(revdep_plan_fixture_contrib(), length(packages)),
    NeedsCompilation = rep("no", length(packages)),
    MD5sum = rep(strrep("a", 32L), length(packages)),
    stringsAsFactors = FALSE
  )
  set_field <- function(package, field, value) {
    database$data[database$data$Package == package, field] <- value
  }
  set_field("uwot", "Imports", "RcppHNSW, pureDep")
  set_field("uwot", "Suggests", "rnndescent")
  set_field("uwot", "NeedsCompilation", "yes")
  set_field("mizeDirect", "Imports", "mize, pureDep")
  set_field("mizeDeep", "Imports", "mizeDirect")
  set_field("hnswDirect", "Imports", "RcppHNSW, nativeDep")
  set_field("hnswDirect", "NeedsCompilation", "yes")
  set_field("blocking", "Imports", "rnndescent, RcppHNSW, nativeDep")
  set_field("blocking", "Suggests", "missingOS")
  set_field("blocking", "NeedsCompilation", "yes")
  set_field("bbknnR", "Imports", "rnndescent, pureDep")
  set_field("blockingDeep", "Imports", "blocking")
  for (index in 1:5) {
    package <- paste0("uwotConsumer", index)
    set_field(package, "Imports", "uwot")
  }
  set_field("uwotConsumer1", "Suggests", "deepOnly")
  set_field("nativeDep", "NeedsCompilation", "yes")
  database$data
}

revdep_plan_fixture_metadata <- function(database) {
  data.frame(
    Package = database$Package,
    Version = database$Version,
    SystemRequirements = ifelse(
      database$Package == "nativeDep",
      "libnative-dev",
      NA_character_
    ),
    stringsAsFactors = FALSE
  )
}

revdep_plan_fixture_contrib <- function() {
  "https://example.test/cran/src/contrib"
}

revdep_plan_fixture_repos <- function() {
  c(CRAN = "https://example.test/cran")
}

revdep_plan_fixture_bioc_repos <- function() {
  c(
    BioCsoft = "https://example.test/bioc",
    revdep_plan_fixture_repos()
  )
}

revdep_plan_fixture_bioc_database <- function() {
  database <- revdep_plan_fixture_database()
  database[database$Package == "hnswDirect", "Imports"] <-
    "RcppHNSW, nativeDep, bioDependency"
  deep <- database[database$Package == "hnswDirect", , drop = FALSE]
  deep$Package <- "hnswDeep"
  deep$Imports <- "hnswDirect"
  deep$NeedsCompilation <- "no"
  database <- rbind(database, deep)
  additions <- database[rep(1L, 5L), , drop = FALSE]
  additions$Package <- c(
    "bioDependency",
    "bioConsumer",
    "hnswDirect",
    "hnswDeep",
    "RcppHNSW"
  )
  additions$Version <- c(
    "1.0.0",
    "1.0.0",
    "9.9.9",
    "9.9.9",
    "9.9.9"
  )
  additions$Depends <- NA_character_
  additions$Imports <- c(
    NA_character_,
    "RcppHNSW",
    NA_character_,
    NA_character_,
    NA_character_
  )
  additions$LinkingTo <- NA_character_
  additions$Suggests <- NA_character_
  additions$Repository <- utils::contrib.url(
    revdep_plan_fixture_bioc_repos()[["BioCsoft"]],
    type = "source"
  )
  additions$NeedsCompilation <- "no"
  rbind(database, additions)
}

revdep_plan_fixture_checkout <- function(package) {
  root <- tempfile(paste0("revdep-plan-", tolower(package), "-"))
  dir.create(root)
  writeLines(
    c(
      paste("Package:", package),
      "Version: 1.0.0.9000"
    ),
    file.path(root, "DESCRIPTION")
  )
  root
}

local_revdep_plan_queries <- function(
  database = revdep_plan_fixture_database(),
  metadata = revdep_plan_fixture_metadata(database),
  .env = parent.frame()
) {
  testthat::local_mocked_bindings(
    revdep_plan_package_database = function(repos) database,
    revdep_plan_cran_database = function() metadata,
    .package = "revdeprunner",
    .env = .env
  )
}

test_that("public workload explains overlapping roots without expanding dependency policy", {
  database <- revdep_plan_fixture_database()
  added <- database[rep(1L, 6L), , drop = FALSE]
  added$Package <- c(
    "RootA",
    "RootB",
    "Shared",
    "Leaf",
    "Ignored",
    "CandidateDep"
  )
  added$Imports <- c("Shared", "Shared, Leaf", "mizeDirect", NA, NA, "Shared")
  added$Suggests <- c("Ignored", rep(NA_character_, 5L))
  added$NeedsCompilation[added$Package == "Leaf"] <- "yes"
  database <- rbind(database, added)
  database$Suggests[
    database$Package == "mizeDirect"
  ] <- "RootA, RootB, missingPkg"
  database$Depends[database$Package == "mizeDirect"] <- "R (>= 4.1)"
  local_revdep_plan_queries(database)
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  cat(
    "Imports: CandidateDep\n",
    file = file.path(root, "DESCRIPTION"),
    append = TRUE
  )
  plan <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )
  expect_setequal(
    plan$requirements$package,
    c(
      "mizeDirect",
      "pureDep",
      "RootA",
      "RootB",
      "Shared",
      "Leaf",
      "CandidateDep"
    )
  )
  rows <- plan$workload
  expect_identical(unique(rows$target), "mizeDirect")
  expect_identical(rows$requirements[rows$relationship == "target"], 7L)
  expect_identical(rows$native_requirements[rows$relationship == "target"], 1L)
  expect_identical(rows$requirements[rows$root == "RootA"], 2L)
  expect_identical(rows$requirements[rows$root == "RootB"], 3L)
  expect_identical(rows$native_requirements[rows$root == "RootB"], 1L)
  expect_identical(rows$requirements[rows$root == "mize"], 2L)
  expect_false(any(rows$root %in% c("R", "missingPkg", "Ignored")))
  expect_true(all(rows$source_builds == rows$requirements))
  expect_true(any(grepl(
    "mizeDirect Suggests RootB: 3",
    capture.output(print(plan)),
    fixed = TRUE
  )))

  local_mocked_bindings(
    revdep_prepare_plan_request = function(...) stop("plan admitted"),
    .package = "revdeprunner"
  )
  legacy <- plan
  legacy$workload <- NULL
  expect_identical(capture.output(print(legacy)), capture.output(print(plan)))
  expect_error(revdep_prepare(legacy), "plan admitted")
  expect_error(revdep_prepare(plan), "plan admitted")
  corrupt <- plan
  corrupt$workload$requirements[[1L]] <- 99L
  expect_error(revdep_prepare(corrupt), "workload explanation differs")
})

test_that("one public planning call substitutes all four package checkouts", {
  database <- revdep_plan_fixture_database()
  local_revdep_plan_queries(database)
  packages <- c("mize", "RcppHNSW", "uwot", "rnndescent")
  roots <- vapply(packages, revdep_plan_fixture_checkout, character(1L))
  on.exit(unlink(roots, recursive = TRUE), add = TRUE)

  plans <- lapply(roots, function(root) {
    revdep_plan(
      root,
      cache = character(),
      repos = revdep_plan_fixture_repos()
    )
  })

  expect_true(all(vapply(plans, inherits, logical(1L), "revdep_plan")))
  expect_identical(
    unname(vapply(plans, function(plan) plan$summary$package, character(1L))),
    packages
  )
  expect_identical(
    unname(vapply(
      plans,
      function(plan) plan$summary$baseline_version,
      character(1L)
    )),
    rep("1.0.0", 4L)
  )
  expect_identical(
    unname(vapply(
      plans,
      function(plan) plan$summary$direct_targets,
      integer(1L)
    )),
    c(1L, 3L, 5L, 3L)
  )
  expect_true(all(vapply(
    plans,
    function(plan) {
      all(plan$targets$selected == (plan$targets$role == "direct"))
    },
    logical(1L)
  )))
  expect_setequal(plans[[1L]]$requirements$package, c("mizeDirect", "pureDep"))
  # uwot is both a selected target and a dependency of other selected targets.
  hnsw <- plans[[2L]]
  expect_equal(sum(hnsw$requirements$package == "uwot"), 1L)
  expect_equal(hnsw$summary$preparation_requirements, nrow(hnsw$requirements))
  expect_true(all(
    hnsw$targets$package[hnsw$targets$selected] %in% hnsw$requirements$package
  ))
  expect_identical(
    names(plans[[1L]]),
    c(
      "summary",
      "targets",
      "requirements",
      "unavailable",
      "repository_alternates",
      "workload"
    )
  )
  expect_identical(
    capture.output(print(plans[[1L]])),
    c(
      paste0(
        "Reverse-dependency plan for mize 1.0.0.9000 ",
        "(repository baseline 1.0.0)"
      ),
      "Baseline repository: CRAN",
      "Target repositories: CRAN",
      "Targets: 1 selected (1 direct; 1 recursive-only candidates)",
      "Preparation: 2 requirements; 0 reusable; 2 source builds (0 native)",
      "Largest target workloads (shared packages overlap):",
      "  mizeDirect: 2 to prepare, including the target (0 declaring compilation)",
      "Largest dependency roots (shared packages overlap):",
      "  mizeDirect Imports pureDep: 1 to prepare (0 declaring compilation)",
      "Comparison checks build each selected target from source on both old/new sides; dependency binaries are reused."
    )
  )
})

test_that("candidate hard dependencies and constraints are separate frozen planning inputs", {
  database <- revdep_plan_fixture_database()
  local_revdep_plan_queries(database)
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  description <- readLines(file.path(root, "DESCRIPTION"))
  writeLines(
    c(description, "Imports: nativeDep (>= 1.0.0)"),
    file.path(root, "DESCRIPTION")
  )
  plan <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )
  expect_true("nativeDep" %in% plan$requirements$package)
  baseline <- attr(plan, "snapshot")$packages
  expect_true(is.na(baseline$Imports[baseline$Package == "mize"]))
  writeLines(
    c(description, "Imports: nativeDep (>= 9.0.0)"),
    file.path(root, "DESCRIPTION")
  )
  expect_error(
    revdep_prepare(plan),
    "dependency requirements have changed",
    fixed = TRUE
  )
  expect_error(
    revdep_plan(root, cache = character(), repos = revdep_plan_fixture_repos()),
    "nativeDep requires >= 9.0.0",
    fixed = TRUE
  )
})

test_that("candidate constraints use the selected target's repository version", {
  database <- revdep_plan_fixture_bioc_database()
  copies <- database$Package == "hnswDirect"
  database$Imports[copies] <- NA_character_
  database$Suggests[copies] <- "RcppHNSW"
  local_revdep_plan_queries(database)
  root <- revdep_plan_fixture_checkout("RcppHNSW")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  path <- file.path(root, "DESCRIPTION")
  description <- readLines(path)
  plan_with_constraint <- function(constraint, target_repos) {
    writeLines(
      c(description, paste0("Imports: hnswDirect (", constraint, ")")),
      path
    )
    revdep_plan(
      root,
      repos = revdep_plan_fixture_bioc_repos(),
      target_repos = target_repos,
      cache = character()
    )
  }

  # CRAN supplies the target at 1.0.0; BioCsoft is listed first and has 9.9.9.
  for (target_repos in list(c("CRAN", "BioCsoft"), NULL)) {
    expect_error(
      plan_with_constraint(">= 5.0.0", target_repos),
      "hnswDirect requires >= 5.0.0; the frozen selected version is 1.0.0.",
      fixed = TRUE
    )
    plan <- plan_with_constraint("< 5.0.0", target_repos)
    requirements <- plan$requirements
    expect_identical(
      requirements$version[requirements$package == "hnswDirect"],
      "1.0.0"
    )
  }
  bioc <- plan_with_constraint(">= 5.0.0", "BioCsoft")
  expect_identical(
    bioc$requirements$version[bioc$requirements$package == "hnswDirect"],
    "9.9.9"
  )
})

test_that("Bioconductor resolves dependencies without widening CRAN targets", {
  database <- revdep_plan_fixture_bioc_database()
  local_revdep_plan_queries(database, revdep_plan_fixture_metadata(database))
  root <- revdep_plan_fixture_checkout("RcppHNSW")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_bioc_repos()
  )

  expanded <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_bioc_repos(),
    target_repos = c("CRAN", "BioCsoft")
  )
  expect_true(
    "bioConsumer" %in% expanded$targets$package[expanded$targets$selected]
  )
  expect_identical(
    expanded$targets$repository[expanded$targets$package == "bioConsumer"],
    "BioCsoft"
  )
  expect_setequal(
    expanded$targets$package,
    c(plan$targets$package, "bioConsumer")
  )
  expect_true("bioDependency" %in% expanded$requirements$package)
  expect_false("bioDependency" %in% expanded$targets$package)
  expect_error(
    revdep_plan(
      root,
      repos = revdep_plan_fixture_bioc_repos(),
      target_repos = "BioCtypo"
    ),
    "target_repos"
  )
  expect_false("bioConsumer" %in% plan$targets$package)
  expect_true("bioDependency" %in% plan$requirements$package)
  expect_identical(plan$summary$direct_targets, 3L)
  expect_identical(plan$summary$baseline_version, "1.0.0")
  hnsw <- plan$targets[plan$targets$package == "hnswDirect", ]
  expect_identical(hnsw$version, "1.0.0")
  expect_identical(hnsw$relationship, "Imports")
  expect_identical(hnsw$needs_compilation, "yes")
  hnsw_deep <- plan$targets[plan$targets$package == "hnswDeep", ]
  expect_identical(hnsw_deep$role, "recursive-strong-only")
  expect_identical(hnsw_deep$direct_roots, "hnswDirect")
})

test_that("default planning adds standard dependency repositories", {
  database <- revdep_plan_fixture_database()
  observed <- NULL
  local_mocked_bindings(
    repositories = revdep_plan_fixture_bioc_repos,
    .package = "BiocManager"
  )
  local_mocked_bindings(
    revdep_plan_package_database = function(repos) {
      observed <<- repos
      database
    },
    revdep_plan_cran_database = function() {
      revdep_plan_fixture_metadata(database)
    },
    .package = "revdeprunner"
  )
  withr::local_options(repos = revdep_plan_fixture_repos())
  root <- revdep_plan_fixture_checkout("RcppHNSW")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(root, cache = character())

  expect_identical(observed[["CRAN"]], revdep_plan_fixture_repos()[["CRAN"]])
  expect_true("BioCsoft" %in% names(observed))
  expect_identical(plan$summary$direct_targets, 3L)
})

test_that("unnamed CRAN policy retains all explicit repository targets", {
  database <- revdep_plan_fixture_bioc_database()
  duplicate <-
    database$Repository ==
      utils::contrib.url(
        revdep_plan_fixture_bioc_repos()[["BioCsoft"]],
        type = "source"
      ) &
    database$Package %in% c("hnswDirect", "hnswDeep", "RcppHNSW")
  database <- database[!duplicate, , drop = FALSE]
  repos <- revdep_plan_fixture_bioc_repos()
  names(repos) <- c("Primary", "Secondary")
  local_revdep_plan_queries(database, revdep_plan_fixture_metadata(database))
  root <- revdep_plan_fixture_checkout("RcppHNSW")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(root, cache = character(), repos = repos)

  expect_true("bioConsumer" %in% plan$targets$package)
  expect_true("bioDependency" %in% plan$requirements$package)
  expect_identical(plan$summary$direct_targets, 4L)
})

test_that("the package checkout is the only required argument", {
  database <- revdep_plan_fixture_database()
  database$Repository <- "https://cloud.r-project.org/src/contrib"
  metadata <- revdep_plan_fixture_metadata(database)
  local_revdep_plan_queries(database, metadata)
  local_mocked_bindings(
    repositories = function() c(CRAN = "@CRAN@"),
    .package = "BiocManager"
  )
  old_cache <- Sys.getenv("CRANCACHE_DIR", unset = NA_character_)
  Sys.setenv(CRANCACHE_DIR = tempfile("missing-crancache-"))
  runtime <- tempfile("revdep-plan-runtime-")
  dir.create(runtime)
  withr::local_envvar(REVDEP_RUNNER_DATA = file.path(runtime, "data"))
  on.exit(
    {
      if (is.na(old_cache)) {
        Sys.unsetenv("CRANCACHE_DIR")
      } else {
        Sys.setenv(CRANCACHE_DIR = old_cache)
      }
    },
    add = TRUE
  )
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(root)

  expect_s3_class(plan, "revdep_plan")
  expect_identical(plan$summary$package, "mize")
  expect_identical(plan$summary$cache_roots, 0L)
})

test_that("automatic reuse rejects a runner binary without build evidence", {
  database <- revdep_plan_fixture_database()
  local_revdep_plan_queries(database)
  root <- revdep_plan_fixture_checkout("rnndescent")
  runtime <- tempfile("revdep-plan-runner-cache-")
  contribution <- file.path(
    runtime,
    "data",
    "binary-cache",
    "src",
    "contrib"
  )
  dir.create(contribution, recursive = TRUE)
  contribution <- normalizePath(contribution, winslash = "/", mustWork = TRUE)
  on.exit(unlink(c(root, runtime), recursive = TRUE), add = TRUE)
  r_major_minor <- sub(
    "^([0-9]+[.][0-9]+).*$",
    "\\1",
    as.character(getRversion())
  )
  built <- paste(
    paste0("R ", r_major_minor, ".0"),
    R.version$platform,
    "2026-09-02",
    "unix",
    sep = "; "
  )
  make_test_archive(
    contribution,
    repository = ".",
    package = "pureDep",
    version = "1.0.0",
    needs_compilation = "no",
    built = built,
    filename = paste0(
      "pureDep_1.0.0_R_",
      R.version$platform,
      ".tar.gz"
    )
  )
  writeLines("Package: pureDep", file.path(contribution, "PACKAGES"))
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(runtime, "data"),
    CRANCACHE_DIR = tempfile("missing-crancache-")
  ))

  plan <- revdep_plan(root, repos = revdep_plan_fixture_repos())
  disabled <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )

  pure <- plan$requirements$package == "pureDep"
  expect_identical(plan$requirements$action[pure], "download-build")
  expect_identical(
    plan$workload$source_builds[
      plan$workload$root == "pureDep" & plan$workload$target == "uwot"
    ],
    1L
  )
  expect_true(is.na(plan$requirements$cache_source[pure]))
  expect_identical(plan$summary$cache_roots, 1L)
  expect_identical(disabled$summary$cache_roots, 0L)
  expect_true(all(disabled$requirements$action == "download-build"))
})

test_that("bounded recursive selection is stable and explains direct roots", {
  local_revdep_plan_queries()
  root <- revdep_plan_fixture_checkout("rnndescent")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  set.seed(20260901)
  random_state <- .Random.seed

  plan <- revdep_plan(
    root,
    recursive = TRUE,
    max_recursive = 2,
    sample_seed = 7,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )
  repeated <- revdep_plan(
    root,
    recursive = TRUE,
    max_recursive = 2,
    sample_seed = 7,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )
  alternate <- revdep_plan(
    root,
    recursive = TRUE,
    max_recursive = 2,
    sample_seed = 8,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )

  expect_identical(.Random.seed, random_state)
  expect_identical(plan, repeated)
  expect_false(identical(plan$summary$sample_key, alternate$summary$sample_key))
  expect_identical(plan$summary$selected_targets, 5L)
  expect_true(all(plan$targets$selected[plan$targets$role == "direct"]))
  expect_identical(
    sort(plan$targets$sample_rank[plan$targets$role != "direct"]),
    seq_len(plan$summary$recursive_only_targets)
  )

  direct <- plan$targets[plan$targets$role == "direct", ]
  expect_identical(
    direct$relationship[match(c("bbknnR", "blocking", "uwot"), direct$package)],
    c("Imports", "Imports", "Suggests")
  )
  recursive <- plan$targets[plan$targets$role != "direct", ]
  expect_identical(
    recursive$direct_roots[recursive$package == "blockingDeep"],
    "blocking"
  )
  expect_true(all(
    recursive$direct_roots[startsWith(recursive$package, "uwotConsumer")] ==
      "uwot"
  ))
  expect_identical(plan$summary$largest_recursive_root, "uwot")
  expect_identical(plan$summary$largest_recursive_root_targets, 5L)
})

test_that("the recursive bound is applied before requirement discovery", {
  local_revdep_plan_queries()
  root <- revdep_plan_fixture_checkout("rnndescent")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(
    root,
    recursive = TRUE,
    max_recursive = 0,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )

  expect_identical(plan$summary$selected_targets, 3L)
  expect_false("deepOnly" %in% plan$requirements$package)
  expect_true(all(is.na(
    plan$targets$preparation_requirements[!plan$targets$selected]
  )))
  expect_false(any(grepl(
    "Selected recursive targets add",
    capture.output(print(plan)),
    fixed = TRUE
  )))
})

test_that("named selection accepts only recursive-only candidates and sampling is exclusive", {
  local_revdep_plan_queries()
  root <- revdep_plan_fixture_checkout("rnndescent")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  plan_named <- function(packages, recursive = TRUE, ...) {
    revdep_plan(
      root,
      recursive = recursive,
      recursive_packages = packages,
      repos = revdep_plan_fixture_repos(),
      cache = character(),
      ...
    )
  }
  packages <- c("blockingDeep", "uwotConsumer1")
  plan <- plan_named(packages)
  expect_identical(plan_named(rev(packages)), plan)
  targets <- plan$targets
  expect_setequal(
    targets$package[targets$selection_reason == "recursive-named"],
    packages
  )
  expect_true(all(is.na(targets$sample_rank)))
  expect_true(is.na(plan$summary$sample_key))
  direct <- plan_named(character())$targets
  expect_identical(direct$selected, direct$role == "direct")

  expect_error(
    plan_named(packages, recursive = FALSE),
    "requires `recursive = TRUE`"
  )
  expect_error(plan_named(packages, max_recursive = 1), "cannot be combined")
  expect_error(plan_named(packages, sample_seed = 1), "cannot be combined")
  expect_error(
    plan_named(c("uwot", "NoSuchPkg")),
    "uwot.*NoSuchPkg|NoSuchPkg.*uwot"
  )
  expect_error(plan_named("blockingdeep"), "blockingdeep", fixed = TRUE)
  for (invalid in list(NA_character_, "", 1L, matrix(packages))) {
    expect_error(plan_named(invalid), "`recursive_packages` must be")
  }
  expect_error(
    revdep_prepare(plan, recursive_packages = packages),
    "cannot be combined with planning arguments"
  )
})

test_that("printed recursive workload counts only packages added to the direct plan", {
  database <- revdep_plan_fixture_database()
  database <- database[
    !database$Package %in% c("blockingDeep", paste0("uwotConsumer", 3:5)),
  ]
  database$Suggests[database$Package == "uwot"] <- "rnndescent, uwotConsumer1"
  database$Suggests[
    database$Package == "uwotConsumer2"
  ] <- "deepOnly, missingOS"
  local_revdep_plan_queries(database)
  root <- revdep_plan_fixture_checkout("rnndescent")
  cache <- tempfile("revdep-plan-recursive-cache-")
  dir.create(cache)
  on.exit(unlink(c(root, cache), recursive = TRUE), add = TRUE)
  make_test_archive(
    cache,
    repository = "cran-bin/src/contrib",
    package = "deepOnly",
    version = "1.0.0",
    needs_compilation = "no",
    built = paste(
      paste("R", getRversion()),
      R.version$platform,
      "unix",
      sep = "; "
    ),
    filename = paste0("deepOnly_1.0.0_R_", R.version$platform, ".tar.gz")
  )

  repos <- revdep_plan_fixture_repos()
  direct <- revdep_plan(root, cache = cache, repos = repos)
  sampled <- revdep_plan(
    root,
    recursive = TRUE,
    max_recursive = 2,
    cache = cache,
    repos = repos
  )
  expect_true("uwotConsumer1" %in% direct$requirements$package)
  expect_setequal(
    setdiff(sampled$requirements$package, direct$requirements$package),
    c("deepOnly", "uwotConsumer2")
  )
  shown <- capture.output(print(sampled))
  expect_true(
    "Selected recursive targets add 2 unique packages to the direct-only plan (1 to build from source)" %in%
      shown
  )
  sampled$workload <- NULL
  expect_identical(capture.output(print(sampled)), shown)
})

test_that("plans report cache reuse and unavailable dependency evidence", {
  database <- revdep_plan_fixture_database()
  local_revdep_plan_queries(database)
  root <- revdep_plan_fixture_checkout("rnndescent")
  cache <- tempfile("revdep-plan-cache-")
  dir.create(cache)
  on.exit(unlink(c(root, cache), recursive = TRUE), add = TRUE)
  r_major_minor <- sub(
    "^([0-9]+[.][0-9]+).*$",
    "\\1",
    as.character(getRversion())
  )
  built <- paste(
    paste0("R ", r_major_minor, ".0"),
    R.version$platform,
    "2026-09-01",
    "unix",
    sep = "; "
  )
  make_test_archive(
    cache,
    repository = "cran-bin/src/contrib",
    package = "pureDep",
    version = "1.0.0",
    needs_compilation = "no",
    built = built,
    filename = paste0(
      "pureDep_1.0.0_R_",
      R.version$platform,
      ".tar.gz"
    )
  )
  before <- snapshot_test_cache(cache)

  plan <- revdep_plan(
    root,
    cache = cache,
    repos = revdep_plan_fixture_repos()
  )

  expect_identical(snapshot_test_cache(cache), before)
  expect_identical(
    plan$requirements$action[plan$requirements$package == "pureDep"],
    "reuse"
  )
  expect_identical(
    plan$requirements$action[plan$requirements$package == "nativeDep"],
    "download-build"
  )
  expect_identical(
    plan$requirements$system_requirements[
      plan$requirements$package == "nativeDep"
    ],
    "libnative-dev"
  )
  expect_identical(
    plan$unavailable$dependency,
    "missingOS"
  )
  expect_identical(plan$unavailable$relationship, "Suggests")
  expect_identical(plan$unavailable$affected_targets, "blocking")
  expect_identical(plan$summary$reusable_binaries, 1L)
  expect_gte(plan$summary$native_source_builds, 1L)
  expect_identical(plan$summary$declared_system_requirements, 1L)
})

test_that("canonical contribution rows win over Recommended alternates", {
  database <- revdep_plan_fixture_database()
  alternate <- database[database$Package == "mize", , drop = FALSE]
  alternate$Version <- "0.9.0"
  alternate$Repository <- paste0(
    revdep_plan_fixture_contrib(),
    "/4.5.0/Recommended"
  )
  local_revdep_plan_queries(rbind(alternate, database))
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )

  expect_identical(plan$summary$baseline_version, "1.0.0")
  expect_identical(plan$summary$repository_alternates, 1L)
  expect_identical(plan$repository_alternates$package, "mize")
  expect_identical(plan$repository_alternates$selected_version, "1.0.0")
  expect_identical(plan$repository_alternates$discarded_version, "0.9.0")
})

test_that("genuinely ambiguous canonical rows remain errors", {
  database <- revdep_plan_fixture_database()
  duplicate <- database[database$Package == "mize", , drop = FALSE]
  duplicate$Version <- "0.9.0"
  local_revdep_plan_queries(rbind(duplicate, database))
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  expect_error(
    revdep_plan(
      root,
      cache = character(),
      repos = revdep_plan_fixture_repos()
    ),
    "duplicate package rows within a repository",
    fixed = TRUE
  )
})

test_that("non-Recommended child repository rows remain errors", {
  database <- revdep_plan_fixture_database()
  alternate <- database[database$Package == "mize", , drop = FALSE]
  alternate$Version <- "0.9.0"
  alternate$Repository <- paste0(
    revdep_plan_fixture_contrib(),
    "/staging"
  )
  local_revdep_plan_queries(rbind(alternate, database))
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  expect_error(
    revdep_plan(
      root,
      cache = character(),
      repos = revdep_plan_fixture_repos()
    ),
    "duplicate package rows within a repository",
    fixed = TRUE
  )
})

test_that("missing CRAN enrichment remains explicit unknown metadata", {
  database <- revdep_plan_fixture_database()
  local_revdep_plan_queries(database, metadata = NULL)
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  plan <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )

  expect_identical(plan$summary$cran_metadata, "unavailable")
  expect_gt(plan$summary$unknown_system_requirements, 0L)
  expect_true(all(
    plan$requirements$system_requirements_status == "unknown"
  ))
})

test_that("public planning controls reject inactive or lossy values", {
  local_revdep_plan_queries()
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  call <- function(...) {
    revdep_plan(
      root,
      ...,
      cache = character(),
      repos = revdep_plan_fixture_repos()
    )
  }

  expect_error(call(recursive = NA), "must be `TRUE` or `FALSE`", fixed = TRUE)
  expect_error(
    call(max_recursive = 1),
    "requires `recursive = TRUE`",
    fixed = TRUE
  )
  expect_error(
    call(recursive = TRUE, sample_seed = 1),
    "requires `max_recursive`",
    fixed = TRUE
  )
  invalid <- c(-1, 1.5, Inf, .Machine$integer.max + 1)
  for (value in invalid) {
    expect_error(
      call(recursive = TRUE, max_recursive = value),
      "non-negative integer",
      fixed = TRUE
    )
  }
})

# This internal seam is exercised directly because it proves that the public
# bounded plan reaches the preparation engine before any downloads or builds.
test_that("bounded public plans create only their selected universe", {
  local_revdep_plan_queries()
  root <- revdep_plan_fixture_checkout("rnndescent")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  plan <- revdep_plan(
    root,
    recursive = TRUE,
    max_recursive = 1L,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )
  runtime <- tempfile("bounded-plan-runtime-")
  dir.create(runtime)
  on.exit(unlink(runtime, recursive = TRUE), add = TRUE)
  storage <- list(
    data = revdeprunner:::ensure_revdep_directory(
      file.path(runtime, "data"),
      "test data"
    ),
    runs = revdeprunner:::ensure_revdep_directory(
      file.path(runtime, "runs"),
      "test runs"
    )
  )
  request <- revdeprunner:::revdep_prepare_plan_request(plan, storage)
  revdeprunner:::validate_public_revdep_plan(plan)
  context <- testthat::with_mocked_bindings(
    revdeprunner:::revdep_prepare_context(plan, request, storage),
    discover_dependency_universe = function(...) {
      stop("Context construction repeated dependency discovery.")
    },
    .package = "revdeprunner"
  )
  selected <- plan$targets$package[plan$targets$selected]

  expect_identical(context$universe$cohort_policy, "selected")
  expect_identical(context$universe$targets$package, selected)
  expect_true(all(
    plan$targets$package[plan$targets$role == "direct"] %in% selected
  ))
  expect_false(any(
    context$universe$dependencies$target %in%
      plan$targets$package[!plan$targets$selected]
  ))
  expect_error(
    revdep_prepare(plan, recursive = FALSE),
    "cannot be combined with planning arguments",
    fixed = TRUE
  )
})

test_that("plans with no selected targets have a typed empty workload", {
  local_revdep_plan_queries()
  root <- revdep_plan_fixture_checkout("mizeDeep")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  plan <- revdep_plan(
    root,
    cache = character(),
    repos = revdep_plan_fixture_repos()
  )
  expect_identical(plan$summary$selected_targets, 0L)
  expect_identical(nrow(plan$workload), 0L)
  expect_type(plan$workload$requirements, "integer")
  expect_false(any(grepl(
    "Largest target workloads",
    capture.output(print(plan)),
    fixed = TRUE
  )))
})

test_that("a missing primary index permits R's fallback and restores warnings", {
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  # A unique URL keeps R's per-session index cache out of the test.
  repo <- paste0("https://example.invalid/", basename(root))
  calls <- character()
  local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      calls <<- c(calls, basename(url))
      if (!endsWith(url, "/fallback/src/contrib/PACKAGES.gz")) {
        warning("unavailable format")
        stop("missing index")
      }
      writeLines(c("Package: mize", "Version: 1.0"), destfile)
      0L
    },
    .package = "utils"
  )
  withr::local_options(warn = 1L)
  plan <- function(path) {
    revdep_plan(root, cache = character(), repos = c(Alt = paste0(repo, path)))
  }
  expect_no_warning(result <- plan("/fallback"))
  expect_identical(result$summary$baseline_version, "1.0")
  expect_identical(calls, c("PACKAGES.rds", "PACKAGES.gz"))
  expect_identical(getOption("warn"), 1L)
  expect_error(plan("/missing"), "Target index unavailable for Alt")
  expect_identical(getOption("warn"), 1L)
})

test_that("an unavailable dependency index stays visible across saved plans", {
  root <- withr::local_tempdir()
  candidate <- file.path(root, "pkg")
  dir.create(candidate)
  write_revdep_run_candidate(candidate)
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "runs")
  ))
  repos <- c(
    CRAN = paste0("file://", root, "/primary"),
    Alt = paste0("file://", root, "/secondary")
  )
  primary <- file.path(root, "primary", "src", "contrib")
  secondary <- file.path(root, "secondary", "src", "contrib")
  dir.create(primary, recursive = TRUE)
  dir.create(secondary, recursive = TRUE)
  writeLines(
    c(
      "Package: SubjectPkg",
      "Version: 0.1",
      "",
      "Package: TestTarget",
      "Version: 1.0",
      "Imports: SubjectPkg"
    ),
    file.path(primary, "PACKAGES")
  )
  file.create(file.path(secondary, "PACKAGES"))
  plan <- function() revdep_plan(candidate, repos = repos, cache = character())
  complete <- plan()
  unlink(file.path(secondary, "PACKAGES"))
  expect_warning(partial <- plan(), "Dependency indexes unavailable: Alt")
  expect_identical(complete$targets, partial$targets)
  local_mocked_bindings(
    acquire_revdep_baseline = function(...) stop("before installation"),
    .package = "revdeprunner"
  )
  expect_error(revdep_prepare(complete), "before installation")
  expect_error(revdep_prepare(partial), "before installation")
  paths <- list.files(
    file.path(root, "data", "checkpoints"),
    pattern = "[.]rds$",
    full.names = TRUE
  )
  expect_setequal(
    vapply(
      paths,
      function(path) readRDS(path)$plan$summary$failed_indexes,
      character(1L)
    ),
    c("", "Alt")
  )
  partial$summary$failed_indexes <- ""
  expect_error(revdep_prepare(partial), "not a valid")
})

test_that("missing target indexes stop both routes, while empty indexes are valid", {
  root <- revdep_plan_fixture_checkout("mize")
  runtime <- withr::local_tempdir()
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(runtime, "data"),
    REVDEP_RUNNER_RUNS = file.path(runtime, "runs")
  ))
  repos <- c(
    CRAN = paste0("file://", runtime, "/cran"),
    Alt = paste0("file://", runtime, "/alt")
  )
  contrib <- file.path(runtime, c("cran", "alt"), "src", "contrib")
  dir.create(contrib[1], recursive = TRUE)
  writeLines(
    c("Package: mize", "Version: 1.0"),
    file.path(contrib[1], "PACKAGES")
  )
  local_mocked_bindings(
    revdep_plan_cran_database = function() stop("unexpected enrichment"),
    .package = "revdeprunner"
  )
  for (operation in list(revdep_plan, revdep_prepare)) {
    expect_error(
      operation(
        root,
        cache = character(),
        repos = repos,
        target_repos = names(repos)
      ),
      "Alt.*file://.*revdep_plan"
    )
  }
  expect_warning(
    partial <- revdep_plan(root, repos = repos, cache = character()),
    "Dependency.*Alt"
  )
  expect_identical(partial$summary$failed_indexes, "Alt")
  dir.create(contrib[2], recursive = TRUE)
  file.create(file.path(contrib[2], "PACKAGES"))
  plan <- revdep_plan(
    root,
    repos = repos,
    target_repos = names(repos),
    cache = character()
  )
  expect_equal(nrow(plan$targets), 0)
  expect_error(revdep_prepare(plan), "No reverse dependencies")
  expect_error(
    revdep_prepare(root, repos = repos, cache = character()),
    "No reverse dependencies"
  )
  expect_length(list.files(runtime, pattern = "[.]rds$", recursive = TRUE), 0L)
})

test_that("the dependency graph follows the selected release in either repository order", {
  root <- revdep_plan_fixture_checkout("RcppHNSW")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  db <- revdep_plan_fixture_bioc_database()
  db$Imports[db$Package == "RcppHNSW"] <- ifelse(
    db$Version[db$Package == "RcppHNSW"] == "1.0.0",
    "mizeDeep",
    "deepOnly"
  )
  local_revdep_plan_queries(db)
  repos <- revdep_plan_fixture_bioc_repos()
  for (order in list(repos, rev(repos))) {
    plan <- revdep_plan(root, repos = order, cache = character())
    expect_identical(plan$summary$baseline_repository, "CRAN")
    expect_true("mizeDeep" %in% plan$requirements$package)
    expect_false("deepOnly" %in% plan$requirements$package)
  }
})

test_that("candidate constraints use R package version equality", {
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  local_revdep_plan_queries()
  for (op in c(">=", "<=", "==", "!=", ">", "<")) {
    writeLines(
      c(
        "Package: mize",
        "Version: 2.0",
        paste0("Imports: pureDep (", op, " 1.0)")
      ),
      file.path(root, "DESCRIPTION")
    )
    plan <- function() {
      revdep_plan(
        root,
        repos = revdep_plan_fixture_repos(),
        cache = character()
      )
    }
    if (op %in% c(">=", "<=", "==")) {
      expect_s3_class(plan(), "revdep_plan")
    } else {
      expect_error(plan(), "pureDep requires", fixed = TRUE)
    }
  }
})

test_that("visible frozen inputs cannot diverge from the supplied plan", {
  root <- revdep_plan_fixture_checkout("mize")
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  local_revdep_plan_queries()
  local_mocked_bindings(
    revdep_runtime_storage = function() stop("storage reached"),
    .package = "revdeprunner"
  )
  plan <- revdep_plan(
    root,
    repos = revdep_plan_fixture_repos(),
    cache = character()
  )
  old <- plan
  attr(old, "trust_external") <- NULL
  expect_error(revdep_prepare(old), "Recreate it with revdep_plan")
  for (table in c("targets", "summary", "requirements")) {
    fields <- switch(
      table,
      targets = c("role", "version", "repository"),
      summary = c("baseline_version", "baseline_repository"),
      requirements = c("package", "version")
    )
    for (field in fields) {
      changed <- plan
      changed[[table]][[field]][1] <- "changed"
      expect_error(revdep_prepare(changed), "not a valid")
    }
  }
})
