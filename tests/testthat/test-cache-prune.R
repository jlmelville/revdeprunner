prune_fixture <- function(root, name = "Example", temp = "tmp") {
  keep <- make_test_archive(root, "cache", name, "1.0", "no")
  folder <- file.path(root, temp)
  dir.create(folder, recursive = TRUE, showWarnings = FALSE)
  copy <- file.path(folder, basename(keep))
  stopifnot(file.copy(keep, copy))
  list(keep = keep, copy = copy)
}

test_that("preview and removal are limited to the same audited temporary files", {
  root <- normalizePath(withr::local_tempdir())
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = root,
    REVDEP_RUNNER_RUNS = file.path(root, "runs"),
    CRANCACHE_DIR = file.path(root, "shared")
  ))
  pair <- prune_fixture(root, temp = "tmp/[ab]")
  pinned <- file.path(root, basename(pair$keep))
  expect_true(file.copy(pair$keep, pinned))
  only <- make_test_archive(root, "temp", "Unique", "1.0", "no")
  hash <- tools::md5sum(c(pair$keep, pinned, only))
  audit <- revdep_cache_audit()
  preview <- revdep_cache_prune()
  expect_s3_class(preview, "revdep_cache_prune")
  expect_match(capture.output(print(preview))[1L], "Dry run")
  expect_true(preview$summary$dry_run)
  expect_equal(preview$summary$removed, 0L)
  expect_equal(preview$summary$would_remove, 1L)
  expect_identical(preview$files$path, pair$copy)
  expect_identical(preview$files$status, "would_remove")
  expect_equal(
    preview$summary$would_remove_bytes,
    audit$summary$temporary_duplicate_bytes
  )
  expect_true(file.exists(pair$copy))

  # This path also matches the glob in the original directory name.
  extra <- file.path(root, "tmp", "a", basename(pair$keep))
  dir.create(dirname(extra))
  expect_true(file.copy(pair$keep, extra))
  removed <- revdep_cache_prune(audit, dry_run = FALSE, workers = 2L)
  expect_identical(removed$files$status, "removed")
  expect_equal(
    removed$summary$removed_bytes,
    preview$summary$would_remove_bytes
  )
  expect_false(file.exists(pair$copy))
  expect_true(dir.exists(dirname(pair$copy)))
  expect_true(file.exists(extra))
  expect_identical(tools::md5sum(names(hash)), hash)
  again <- revdep_cache_prune(audit, dry_run = FALSE)
  expect_identical(again$files$status, "skipped")
  expect_equal(again$summary$removed_bytes, 0)
  expect_true(file.exists(extra))
})

test_that("pruning skips changed pairs, missing matches and links", {
  root <- normalizePath(withr::local_tempdir())
  missing <- prune_fixture(root, "Missing")
  changed <- prune_fixture(root, "Changed")
  linked <- prune_fixture(root, "Linked")
  alias <- prune_fixture(root, "Alias")
  good <- prune_fixture(root, "Good")
  audit <- revdep_cache_audit(root)
  expect_true(all(file.remove(missing$keep, alias$copy)))
  expect_true(file.symlink(alias$keep, alias$copy))
  expect_true(file.link(linked$copy, file.path(root, "alias")))
  # Both new archives are valid and still identical to one another.
  replacement <- make_test_archive(root, "other", "Changed", "1.0", "yes")
  expect_true(file.copy(replacement, changed$keep, overwrite = TRUE))
  expect_true(file.copy(replacement, changed$copy, overwrite = TRUE))

  result <- revdep_cache_prune(audit, dry_run = FALSE)
  expect_equal(result$summary$skipped, 4L)
  expect_identical(
    result$files$path[result$files$status == "removed"],
    good$copy
  )
  expect_false(file.exists(good$copy))
  expect_true(all(file.exists(c(
    missing$copy,
    changed$copy,
    linked$copy,
    alias$copy,
    good$keep
  ))))
  expect_identical(Sys.readlink(alias$copy), alias$keep)
})

test_that("new references protect copies and unreadable records block removal", {
  root <- normalizePath(withr::local_tempdir())
  data <- normalizePath(withr::local_tempdir())
  pair <- prune_fixture(root)
  record <- file.path(root, "plan.rds")
  saveRDS(structure(list(), class = "revdep_plan"), record)
  audit <- revdep_cache_audit(c(root, data), records = record)
  checkpoint <- file.path(data, "checkpoints", "prepare-v6-example.rds")
  dir.create(dirname(checkpoint))
  saveRDS(
    list(
      version = "revdeprunner-prepare-state/v6",
      initialization = list(paths = list(root = dirname(pair$copy)))
    ),
    checkpoint
  )
  blocked <- revdep_cache_prune(audit, dry_run = FALSE)
  expect_match(blocked$files$reason, "referenced")
  expect_true(file.exists(pair$copy))
  expect_true(file.remove(checkpoint))
  saveRDS(
    structure(list(), class = "revdep_plan", cache_roots = dirname(pair$copy)),
    record
  )
  expect_match(revdep_cache_prune(audit)$files$reason, "referenced")
  writeLines("damaged", record)
  expect_error(revdep_cache_prune(audit, dry_run = FALSE), "unreadable records")
  damaged <- revdep_cache_audit(root, records = record)
  expect_error(revdep_cache_prune(damaged), "unreadable records")
  expect_true(file.exists(pair$copy))
})

test_that("empty audits are safe and invalid controls cannot authorize deletion", {
  root <- withr::local_tempdir()
  audit <- revdep_cache_audit(root)
  expect_equal(nrow(revdep_cache_prune(audit)$files), 0L)
  expect_equal(revdep_cache_prune(audit, dry_run = FALSE)$summary$removed, 0L)
  expect_error(revdep_cache_prune(NULL), "audit")
  expect_error(revdep_cache_prune(audit, dry_run = 0), "dry_run")
  expect_error(revdep_cache_prune(audit, dry_run = NA), "dry_run")
  expect_error(revdep_cache_prune(audit, workers = 0L), "workers")
})

test_that("a failed removal is reported without counting its bytes", {
  root <- withr::local_tempdir()
  pair <- prune_fixture(root)
  folder <- dirname(pair$copy)
  audit <- revdep_cache_audit(root)
  withr::defer(Sys.chmod(folder, "0755"))
  Sys.chmod(folder, "0555")
  skip_if(file.access(folder, 2L) == 0L, "Cannot simulate a read-only folder")
  result <- revdep_cache_prune(audit, dry_run = FALSE)
  expect_equal(result$summary$failed, 1L)
  expect_equal(result$summary$removed_bytes, 0)
  expect_true(nzchar(result$files$reason))
  expect_true(all(file.exists(c(pair$copy, pair$keep))))
})
