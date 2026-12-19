source_prune_fixture <- function(root, repo = "cran", names = "Example") {
  dir <- file.path("R-crancache", repo, "src", "contrib")
  paths <- vapply(
    names,
    function(name) {
      make_test_archive(root, dir, name, "1.0", "no")
    },
    character(1L),
    USE.NAMES = FALSE
  )
  contrib <- file.path(root, dir)
  cranlike::create_empty_PACKAGES(contrib)
  cranlike::add_PACKAGES(basename(paths), dir = contrib)
  keep <- file.path(root, "saved", basename(paths))
  dir.create(file.path(root, "saved"), showWarnings = FALSE)
  stopifnot(all(file.copy(paths, keep)))
  data.frame(path = paths, duplicate_of = keep)
}

test_that("whole source repositories are previewed and emptied with their indexes", {
  root <- normalizePath(withr::local_tempdir())
  pairs <- source_prune_fixture(root, names = c("Zed", "Example"))
  other <- source_prune_fixture(root, "bioc", "Another")
  # One retained path can protect a copy in more than one repository.
  repo <- dirname(other$path)
  extra <- file.path(repo, basename(pairs$path[1L]))
  expect_true(file.copy(pairs$path[1L], extra))
  cranlike::add_PACKAGES(basename(extra), dir = repo)
  pairs <- rbind(
    pairs,
    other,
    data.frame(
      path = extra,
      duplicate_of = pairs$duplicate_of[1L]
    )
  )
  binary <- make_test_archive(
    root,
    "R-crancache/cran-bin/src/contrib",
    "Example",
    "1.0",
    "no",
    built = "R 4.5.2; x86_64-pc-linux-gnu; 2026-08-29; unix"
  )
  dirs <- unique(dirname(pairs$path))
  all_files <- list.files(root, recursive = TRUE, full.names = TRUE)
  before <- tools::md5sum(all_files)
  audit <- revdep_cache_audit(root)
  # The audit can rank the copy inside a retired repository first.
  expect_true(any(is.na(audit$archives$duplicate_of[
    audit$archives$path %in% pairs$path
  ])))
  preview <- revdep_cache_prune_sources(audit, pairs)
  expect_s3_class(preview, "revdep_cache_prune")
  expect_match(capture.output(print(preview))[1L], "Dry run.*4 source")
  expect_true(preview$summary$dry_run)
  expect_equal(preview$summary$repositories, 2L)
  expect_equal(preview$summary$would_remove, 4L)
  expect_equal(preview$summary$removed, 0L)
  expect_identical(preview$files$duplicate_of, pairs$duplicate_of)
  expect_identical(tools::md5sum(all_files), before)

  removed <- revdep_cache_prune_sources(audit, pairs, dry_run = FALSE)
  expect_equal(removed$summary$removed, 4L)
  expect_equal(
    removed$summary$removed_bytes,
    preview$summary$would_remove_bytes
  )
  expect_false(any(file.exists(pairs$path)))
  keep <- unique(c(binary, pairs$duplicate_of))
  expect_identical(tools::md5sum(keep), before[keep])
  for (dir in dirs) {
    expect_identical(
      list.files(dirname(dir), all.files = TRUE, no.. = TRUE),
      "contrib"
    )
    expect_setequal(
      list.files(dir),
      c("PACKAGES", "PACKAGES.gz", "PACKAGES.rds", "PACKAGES.db")
    )
    expect_equal(nrow(read.dcf(file.path(dir, "PACKAGES"))), 0L)
    expect_length(readLines(file.path(dir, "PACKAGES.gz")), 0L)
    expect_equal(nrow(readRDS(file.path(dir, "PACKAGES.rds"))), 0L)
    expect_equal(nrow(cranlike::package_versions(dir)), 0L)
  }
  expect_error(
    revdep_cache_prune_sources(audit, pairs, dry_run = FALSE),
    "every audited"
  )
  expect_true(all(file.exists(keep)))
})

test_that("source pruning requires complete private repositories and outside matches", {
  root <- normalizePath(withr::local_tempdir())
  pairs <- source_prune_fixture(root, names = c("First", "Second"))
  audit <- revdep_cache_audit(root)
  expect_error(revdep_cache_prune_sources(audit, pairs, dry_run = 0), "dry_run")
  expect_error(revdep_cache_prune_sources(audit, pairs[1L, ]), "every audited")
  expect_error(revdep_cache_prune_sources(audit, rbind(pairs, pairs)), "unique")
  missing <- pairs
  missing$duplicate_of[1L] <- NA_character_
  expect_error(revdep_cache_prune_sources(audit, missing), "retained")
  inside <- pairs
  inside$duplicate_of <- pairs$path
  expect_error(revdep_cache_prune_sources(audit, inside), "outside")
  wrong <- pairs
  wrong$duplicate_of <- rev(pairs$duplicate_of)
  expect_error(revdep_cache_prune_sources(audit, wrong), "ineligible")
  binary <- source_prune_fixture(root, "cran-bin", "Binary")
  expect_error(
    revdep_cache_prune_sources(revdep_cache_audit(root), binary),
    "private"
  )
  expect_true(all(file.exists(pairs$path)))
})

test_that("the active crancache is protected", {
  skip_if_not_installed("crancache")
  root <- normalizePath(withr::local_tempdir())
  withr::local_envvar(c(CRANCACHE_DIR = file.path(root, "R-crancache")))
  pairs <- source_prune_fixture(root)
  expect_error(
    revdep_cache_prune_sources(revdep_cache_audit(root), pairs),
    "private"
  )
})

test_that("unexpected entries and damaged indexes block the entire selection", {
  root <- normalizePath(withr::local_tempdir())
  pairs <- rbind(
    source_prune_fixture(root),
    source_prune_fixture(root, "bioc", "Other")
  )
  repo <- dirname(pairs$path[2L])
  audit <- revdep_cache_audit(root)
  remove <- function() revdep_cache_prune_sources(audit, pairs, dry_run = FALSE)
  extra <- file.path(repo, ".unreviewed")
  expect_true(file.create(extra))
  expect_error(remove(), "Unexpected")
  expect_true(file.remove(extra))
  index <- file.path(repo, "PACKAGES.rds")
  original <- readRDS(index)
  original[, "File"] <- "other.tar.gz"
  saveRDS(original, index)
  expect_error(remove(), "indexes differ")
  expect_true(all(file.exists(pairs$path)))
})

test_that("source pruning rechecks the recorded paths, links and retained bytes", {
  root <- normalizePath(withr::local_tempdir())
  pairs <- source_prune_fixture(root)
  plan <- file.path(root, "plan.rds")
  saveRDS(structure(list(), class = "revdep_plan"), plan)
  audit <- revdep_cache_audit(root, records = plan)
  remove <- function() revdep_cache_prune_sources(audit, pairs, dry_run = FALSE)
  saveRDS(
    structure(list(), class = "revdep_plan", cache_roots = dirname(pairs$path)),
    plan
  )
  expect_error(remove(), "referenced")
  saveRDS(structure(list(), class = "revdep_plan"), plan)
  alias <- file.path(root, "alias")
  expect_true(file.link(pairs$path, alias))
  expect_error(remove(), "ineligible")
  expect_true(file.remove(alias))
  other <- make_test_archive(root, "new", "Example", "1.0", "yes")
  expect_true(file.copy(other, pairs$duplicate_of, overwrite = TRUE))
  expect_error(remove(), "changed")
  expect_true(file.remove(pairs$duplicate_of))
  expect_error(remove(), "Missing")
  expect_true(file.symlink(pairs$path, pairs$duplicate_of))
  expect_error(remove(), "Missing")
  expect_true(file.exists(pairs$path))
})
