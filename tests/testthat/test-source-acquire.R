# These private tests protect the network-to-source-cache boundary. They use
# tiny local source repositories and never contact an external service.

make_source_download_fixture <- function(
  build_archive_package = "BuildPkg",
  corrupt_build = FALSE,
  build_md5 = NULL,
  build_filename = "BuildPkg_2.0.tar.gz",
  planned_build_file = NA_character_
) {
  fixture <- make_source_acquisition_fixture()
  repository_root <- file.path(fixture$root, "repository")
  secondary_root <- file.path(fixture$root, "secondary-repository")
  dir.create(repository_root)
  dir.create(secondary_root)

  build_archive <- make_test_archive(
    repository_root,
    "src/contrib",
    build_archive_package,
    "2.0",
    "yes",
    filename = build_filename
  )
  if (corrupt_build) {
    writeBin(charToRaw("not a source archive"), build_archive)
  }
  file_archive <- make_test_archive(
    repository_root,
    "src/contrib/custom",
    "FilePkg",
    "3.0",
    "no",
    filename = "FilePkg_3.0.tar.gz"
  )

  primary <- paste0(
    "file://",
    normalizePath(
      file.path(repository_root, "src/contrib"),
      winslash = "/",
      mustWork = TRUE
    )
  )
  secondary <- paste0(
    "file://",
    normalizePath(secondary_root, winslash = "/", mustWork = TRUE)
  )
  repositories <- c(CRAN = primary, Secondary = secondary)
  database <- source_acquisition_fixture_database()
  original <- source_acquisition_fixture_repositories()
  database$Repository[database$Repository == original[["CRAN"]]] <- primary
  database$Repository[database$Repository == original[["Secondary"]]] <-
    secondary
  observed_build_md5 <- digest::digest(
    build_archive,
    algo = "md5",
    file = TRUE,
    serialize = FALSE
  )
  database$MD5sum[
    database$Package == "BuildPkg" & database$Version == "2.0"
  ] <- if (is.null(build_md5)) observed_build_md5 else build_md5
  database$File[
    database$Package == "BuildPkg" & database$Version == "2.0"
  ] <- planned_build_file
  database$MD5sum[database$Package == "FilePkg"] <- NA_character_

  contracts <- source_acquisition_fixture_contracts(database, repositories)
  plan <- build_source_acquisition_plan(fixture, contracts)
  fixture$download_contracts <- contracts
  fixture$source_plan <- plan
  fixture$repository_root <- repository_root
  fixture$build_archive <- build_archive
  fixture$file_archive <- file_archive
  fixture
}

acquire_fixture_source <- function(fixture, package, previous = NULL) {
  revdeprunner:::acquire_source_artifact_in_context(
    package,
    fixture$source_plan,
    fixture$path_plan,
    previous = previous,
    cache_observations = fixture$binary_reuse$observations
  )
}

validate_fixture_acquisition <- function(fixture, acquisition) {
  revdeprunner:::validate_source_acquisition_record(
    acquisition,
    fixture$source_plan,
    fixture$path_plan
  )
}

source_download_staging_files <- function(fixture) {
  staging <- file.path(
    fixture$paths[[3L]],
    fixture$path_plan$run_id,
    "source-downloads"
  )
  if (!dir.exists(staging)) {
    return(character())
  }
  list.files(staging, all.files = TRUE, no.. = TRUE, full.names = TRUE)
}

source_cache_snapshot <- function(fixture) {
  cache <- file.path(fixture$paths[[2L]], "source-cache")
  if (!dir.exists(cache)) {
    return(data.frame())
  }
  snapshot_test_cache(cache)
}

test_that("source acquisition downloads, validates, caches, and reuses", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  repository_before <- snapshot_test_cache(fixture$repository_root)
  cache_before <- snapshot_test_cache(fixture$paths[[4L]])

  acquisition <- acquire_fixture_source(fixture, "BuildPkg")

  expect_s3_class(acquisition, "revdeprunner_source_acquisition")
  expect_identical(
    names(acquisition),
    c(
      "schema_version",
      "acquisition_id",
      "source_plan_id",
      "path_plan_id",
      "package",
      "version",
      "source_url",
      "expected_md5",
      "artifact",
      "cache_path"
    )
  )
  expect_identical(
    acquisition$schema_version,
    "revdeprunner-source-acquisition/v3"
  )
  expect_match(acquisition$acquisition_id, "^sha256:[a-f0-9]{64}$")
  expect_identical(acquisition$package, "BuildPkg")
  expect_identical(acquisition$version, "2.0")
  expect_identical(acquisition$artifact$archive_type, "source")
  expect_true(is.na(acquisition$artifact$lane_id))
  expect_identical(
    acquisition$artifact$sha256,
    digest::digest(
      fixture$build_archive,
      algo = "sha256",
      file = TRUE,
      serialize = FALSE
    )
  )
  expect_true(file.exists(acquisition$cache_path))
  expect_identical(
    basename(dirname(acquisition$cache_path)),
    acquisition$expected_md5
  )
  expect_true(file.exists(file.path(
    revdeprunner:::runner_source_cache_contrib(fixture$path_plan),
    "PACKAGES"
  )))
  expect_false(dir.exists(file.path(fixture$paths[[2L]], "warehouse")))
  expect_invisible(validate_fixture_acquisition(fixture, acquisition))
  expect_length(source_download_staging_files(fixture), 0L)
  expect_identical(
    snapshot_test_cache(fixture$repository_root),
    repository_before
  )
  expect_identical(snapshot_test_cache(fixture$paths[[4L]]), cache_before)

  testthat::local_mocked_bindings(
    source_download_file = function(url, destination) {
      stop("the downloader must not run", call. = FALSE)
    },
    .package = "revdeprunner"
  )
  reused <- acquire_fixture_source(fixture, "BuildPkg", acquisition)
  expect_identical(reused, acquisition)
  expect_length(source_download_staging_files(fixture), 0L)
})

test_that("source acquisition refuses to overwrite corrupted pinned evidence", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  first <- acquire_fixture_source(fixture, "BuildPkg")
  writeBin(charToRaw("stale source"), first$cache_path)
  expect_error(acquire_fixture_source(fixture, "BuildPkg"), "SHA-256")
  expect_identical(
    readBin(first$cache_path, "raw", 12L),
    charToRaw("stale source")
  )
  expect_length(source_download_staging_files(fixture), 0L)
})

test_that("source acquisition supports an absent repository MD5", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)

  acquisition <- acquire_fixture_source(fixture, "FilePkg")

  expect_true(is.na(acquisition$expected_md5))
  expect_identical(
    acquisition$source_url,
    paste0(
      "file://",
      normalizePath(
        file.path(fixture$repository_root, "src/contrib"),
        winslash = "/",
        mustWork = TRUE
      ),
      "/custom/FilePkg_3.0.tar.gz"
    )
  )
  expect_identical(acquisition$artifact$package, "FilePkg")
  expect_invisible(validate_fixture_acquisition(fixture, acquisition))
  expect_length(source_download_staging_files(fixture), 0L)

  local_mocked_bindings(
    source_download_file = function(url, destination) {
      stop("the unverified source must be fetched")
    },
    .package = "revdeprunner"
  )
  expect_error(
    acquire_fixture_source(fixture, "FilePkg"),
    "the unverified source must be fetched",
    fixed = TRUE
  )
})

test_that("source acquisition cleans failed and partial downloads", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  cache_before <- source_cache_snapshot(fixture)
  testthat::local_mocked_bindings(
    source_download_file = function(url, destination) {
      writeBin(charToRaw("partial download"), destination)
      7L
    },
    .package = "revdeprunner"
  )

  expect_error(
    acquire_fixture_source(fixture, "BuildPkg"),
    "nonzero status",
    fixed = TRUE
  )
  expect_length(source_download_staging_files(fixture), 0L)
  expect_identical(source_cache_snapshot(fixture), cache_before)
})

test_that("source acquisition rejects checksum and archive mismatches", {
  wrong_md5 <- make_source_download_fixture(build_md5 = strrep("0", 32L))
  on.exit(unlink(wrong_md5$root, recursive = TRUE), add = TRUE)
  wrong_md5_before <- source_cache_snapshot(wrong_md5)
  expect_error(
    acquire_fixture_source(wrong_md5, "BuildPkg"),
    "MD5 does not match",
    fixed = TRUE
  )
  expect_length(source_download_staging_files(wrong_md5), 0L)
  expect_identical(source_cache_snapshot(wrong_md5), wrong_md5_before)

  corrupt <- make_source_download_fixture(corrupt_build = TRUE)
  on.exit(unlink(corrupt$root, recursive = TRUE), add = TRUE)
  corrupt_before <- source_cache_snapshot(corrupt)
  expect_error(
    acquire_fixture_source(corrupt, "BuildPkg"),
    "archive validation failed",
    fixed = TRUE
  )
  expect_length(source_download_staging_files(corrupt), 0L)
  expect_identical(source_cache_snapshot(corrupt), corrupt_before)

  wrong_package <- make_source_download_fixture(
    build_archive_package = "OtherPkg"
  )
  on.exit(unlink(wrong_package$root, recursive = TRUE), add = TRUE)
  wrong_package_before <- source_cache_snapshot(wrong_package)
  expect_error(
    acquire_fixture_source(wrong_package, "BuildPkg"),
    "archive validation failed",
    fixed = TRUE
  )
  expect_length(source_download_staging_files(wrong_package), 0L)
  expect_identical(
    source_cache_snapshot(wrong_package),
    wrong_package_before
  )

  mismatched_name <- make_source_download_fixture(
    build_filename = "MirrorBlob_9.9.tar.gz",
    planned_build_file = "MirrorBlob_9.9.tar.gz"
  )
  on.exit(unlink(mismatched_name$root, recursive = TRUE), add = TRUE)
  cache <- revdeprunner:::runner_source_cache_contrib(mismatched_name$path_plan)
  dir.create(cache, recursive = TRUE)
  expect_true(file.copy(
    mismatched_name$build_archive,
    file.path(cache, "BuildPkg_2.0.tar.gz")
  ))
  mismatched_name_before <- source_cache_snapshot(mismatched_name)
  expect_error(
    acquire_fixture_source(mismatched_name, "BuildPkg"),
    "archive validation failed",
    fixed = TRUE
  )
  expect_length(source_download_staging_files(mismatched_name), 0L)
  expect_identical(
    source_cache_snapshot(mismatched_name),
    mismatched_name_before
  )
})

test_that("source acquisition refuses absent packages and linked staging", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  cache_before <- source_cache_snapshot(fixture)
  expect_error(
    acquire_fixture_source(fixture, "MissingPkg"),
    "one available planned source",
    fixed = TRUE
  )
  expect_length(source_download_staging_files(fixture), 0L)
  expect_identical(source_cache_snapshot(fixture), cache_before)

  run_root <- file.path(fixture$paths[[3L]], fixture$path_plan$run_id)
  outside <- file.path(fixture$root, "outside-downloads")
  dir.create(run_root)
  dir.create(outside)
  linked <- suppressWarnings(
    file.symlink(outside, file.path(run_root, "source-downloads"))
  )
  if (isTRUE(linked)) {
    expect_error(
      acquire_fixture_source(fixture, "BuildPkg"),
      "must not be a symbolic link",
      fixed = TRUE
    )
  } else {
    succeed()
  }
  expect_length(list.files(outside, all.files = TRUE, no.. = TRUE), 0L)
  expect_identical(source_cache_snapshot(fixture), cache_before)
})

test_that("source acquisition validation rejects mutation and stale payloads", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  acquisition <- acquire_fixture_source(fixture, "BuildPkg")

  changed <- acquisition
  changed$source_url <- NULL
  expect_error(
    validate_fixture_acquisition(fixture, changed),
    "invalid structure",
    fixed = TRUE
  )

  changed <- acquisition
  changed$source_url <- sub("BuildPkg", "OtherPkg", changed$source_url)
  expect_error(
    validate_fixture_acquisition(fixture, changed),
    "does not match its planned source",
    fixed = TRUE
  )

  changed <- acquisition
  changed$acquisition_id <- paste0("sha256:", strrep("0", 64L))
  expect_error(
    validate_fixture_acquisition(fixture, changed),
    "identity does not match",
    fixed = TRUE
  )

  writeBin(charToRaw("changed"), acquisition$cache_path)
  testthat::local_mocked_bindings(
    source_download_file = function(url, destination) {
      stop("the downloader must not run", call. = FALSE)
    },
    .package = "revdeprunner"
  )
  expect_error(
    acquire_fixture_source(fixture, "BuildPkg", acquisition),
    "SHA-256 identity",
    fixed = TRUE
  )
  expect_error(
    validate_fixture_acquisition(fixture, acquisition),
    "SHA-256 identity",
    fixed = TRUE
  )
})

test_that("a second archive of the same version preserves the first acquisition", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  first <- acquire_fixture_source(fixture, "BuildPkg")
  make_test_archive(
    fixture$repository_root,
    "src/contrib",
    "BuildPkg",
    "2.0",
    "no"
  )
  second <- fixture
  rows <- second$source_plan$sources$package == "BuildPkg"
  second$source_plan$sources$expected_md5[rows] <- unname(tools::md5sum(
    fixture$build_archive
  ))
  other <- acquire_fixture_source(second, "BuildPkg")
  expect_false(identical(first$cache_path, other$cache_path))
  expect_invisible(validate_fixture_acquisition(fixture, first))
  unlink(fixture$build_archive)
  expect_identical(
    revdeprunner:::acquire_source_artifact_in_context(
      "BuildPkg",
      fixture$source_plan,
      fixture$path_plan
    ),
    first
  )
})

test_that("the same release version can have two distinct pinned baseline archives", {
  fixture <- make_source_download_fixture()
  on.exit(unlink(fixture$root, recursive = TRUE), add = TRUE)
  contracts <- fixture$download_contracts
  prepare <- function(needs_compilation) {
    path <- make_test_archive(
      fixture$repository_root,
      "src/contrib",
      "SubjectPkg",
      "0.1",
      needs_compilation
    )
    db <- contracts$snapshot$packages
    db$MD5sum[db$Package == "SubjectPkg"] <- unname(tools::md5sum(path))
    source_acquisition_fixture_contracts(db, contracts$snapshot$repositories)
  }
  acquire <- function(x) {
    revdeprunner:::acquire_revdep_baseline(
      x$cohort,
      x$snapshot,
      fixture$path_plan$data_root,
      fixture$path_plan
    )
  }
  first <- prepare("no")
  original <- acquire(first)
  second <- prepare("yes")
  changed <- acquire(second)
  expect_false(identical(original$sha256, changed$sha256))
  expect_identical(acquire(first), original)
  expect_identical(acquire(second), changed)
})

# This is the validation boundary reached on a live workspace resume. The
# indexes and archive names remain unchanged throughout the substitution.
test_that("stock staging rejects substituted archive bytes with matching metadata", {
  root <- withr::local_tempdir()
  for (kind in c("source", "binary")) {
    built <- if (kind == "binary") {
      "R 4.5.2; x86_64-pc-linux-gnu; 2026-08-29; unix"
    }
    original <- make_test_archive(root, kind, "OldPkg", "1.0", "no", built)
    expected <- data.frame(
      package = "OldPkg",
      version = "1.0",
      archive_name = basename(original),
      sha256 = digest::digest(original, algo = "sha256", file = TRUE)
    )
    directory <- file.path(root, kind, "staged")
    manifest <- revdeprunner:::seed_stock_cache_repository(
      original,
      expected,
      directory
    )
    make_test_archive(directory, ".", "OldPkg", "1.0", "yes", built)
    expect_error(
      revdeprunner:::validate_stock_cache_repository(directory, manifest),
      "artifact hash differs"
    )
  }
})
