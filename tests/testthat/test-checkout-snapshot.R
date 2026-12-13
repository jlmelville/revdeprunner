# Directly test the identity/copy boundary without running package installation.
test_that("checkout snapshots prune excluded roots before inspecting their contents", {
  root <- tempfile("checkout-snapshot-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)
  source <- file.path(root, "source")
  copied <- file.path(root, "copied")
  dir.create(source)
  dir.create(copied)
  dir.create(file.path(source, "R"))
  writeLines(
    c("Package: SubjectPkg", "Version: 0.2"),
    file.path(source, "DESCRIPTION")
  )
  writeLines(
    "subject_value <- function() 42L",
    file.path(source, "R", "subject.R")
  )
  before <- revdeprunner:::checkout_identity(source, "SubjectPkg")
  for (excluded in c(".git", ".Rproj.user", "revdep")) {
    dir.create(file.path(source, excluded))
    expect_true(file.symlink(
      file.path(source, "DESCRIPTION"),
      file.path(source, excluded, "linked-file")
    ))
  }
  expect_identical(
    revdeprunner:::checkout_identity(source, "SubjectPkg"),
    before
  )
  revdeprunner:::stock_adapter_copy_checkout(source, copied)
  expect_identical(
    revdeprunner:::checkout_identity(copied, "SubjectPkg"),
    before
  )
  writeLines(
    "subject_value <- function() 43L",
    file.path(source, "R", "subject.R")
  )
  expect_false(identical(
    revdeprunner:::checkout_identity(source, "SubjectPkg"),
    before
  ))
})

test_that("checkout identity includes execute bits and rejects nested directory links", {
  root <- withr::local_tempdir()
  write_revdep_run_candidate(root)
  file <- file.path(root, "configure")
  writeLines("#!/bin/sh", file)
  Sys.chmod(file, "0755")
  before <- revdeprunner:::checkout_identity(root, "SubjectPkg")
  Sys.chmod(file, "0644")
  after <- revdeprunner:::checkout_identity(root, "SubjectPkg")
  expect_false(identical(before, after))
  expect_true(file.symlink(
    withr::local_tempdir(),
    file.path(root, "R", "link")
  ))
  expect_error(
    revdeprunner:::checkout_identity(root, "SubjectPkg"),
    "symbolic links"
  )
  expect_error(
    revdeprunner:::stock_adapter_copy_checkout(root, withr::local_tempdir()),
    "symbolic links"
  )
})

test_that("a private umask preserves an executable checkout identity", {
  root <- withr::local_tempdir()
  copy <- withr::local_tempdir()
  write_revdep_run_candidate(root)
  configure <- file.path(root, "configure")
  writeLines("#!/bin/sh", configure)
  Sys.chmod(configure, "0755", use_umask = FALSE)
  previous <- Sys.umask("0077")
  on.exit(Sys.umask(previous), add = TRUE)
  revdeprunner:::stock_adapter_copy_checkout(root, copy)
  expect_identical(
    revdeprunner:::checkout_identity(copy, "SubjectPkg"),
    revdeprunner:::checkout_identity(root, "SubjectPkg")
  )
})
