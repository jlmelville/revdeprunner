test_that("the default audit leaves missing stores alone and validates inputs", {
  root <- withr::local_tempdir()
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "runs"),
    CRANCACHE_DIR = file.path(root, "shared")
  ))
  empty <- revdep_cache_audit()
  expect_s3_class(empty, "revdep_cache_audit")
  expect_equal(empty$summary$allocated_bytes, 0)
  expect_length(list.files(root, all.files = TRUE, no.. = TRUE), 0)
  expect_error(revdep_cache_audit(""), "paths")
  expect_error(revdep_cache_audit(root, records = NA_character_), "records")
  expect_error(revdep_cache_audit(root, workers = 1.5), "workers")
  expect_error(revdep_cache_audit(root, verbose = NA), "verbose")
})

test_that("the audit separates duplicate bytes from referenced paths and hard links", {
  root <- normalizePath(withr::local_tempdir())
  tmp <- file.path(root, "Rtmp1234")
  source <- make_test_archive(root, "pkgcache", "Example", "1.0", "no")
  pak <- paste0(source, "-", R.version$platform)
  expect_true(file.rename(source, pak))
  dir.create(tmp)
  copy <- file.path(tmp, basename(source))
  expect_true(file.copy(pak, copy))
  make_test_archive(root, "other", "Example", "1.0", "yes")
  expect_true(file.link(pak, file.path(root, basename(pak))))
  expect_true(file.symlink(root, file.path(root, "cycle")))
  expect_true(file.symlink(pak, file.path(root, "alias_1.0.tar.gz")))
  writeLines("test fixture", file.path(root, "dataset.zip"))
  audit <- revdep_cache_audit(c(root, root, tmp))
  expect_equal(audit$summary$files, 5)
  expect_equal(audit$summary$archives, 4)
  expect_equal(
    sum(audit$storage$allocated_bytes),
    audit$summary$allocated_bytes
  )
  archives <- audit$archives
  copies <- archives[!is.na(archives$duplicate_of), ]
  expect_identical(copies$path, copy)
  expect_true(copies$temporary_duplicate)
  expect_identical(
    unname(tools::md5sum(copies$duplicate_of)),
    unname(tools::md5sum(copy))
  )
  expect_equal(audit$summary$duplicate_bytes, copies$allocated_bytes)
  expect_equal(audit$summary$temporary_duplicate_bytes, copies$allocated_bytes)
  expect_equal(
    sum(archives$allocated_bytes[archives$links == 2]),
    copies$allocated_bytes
  )
  expect_match(capture.output(print(audit))[1L], "Cache audit")

  saved <- file.path(root, "plan.rds")
  saveRDS(structure(list(), class = "revdep_plan", cache_roots = tmp), saved)
  protected <- revdep_cache_audit(root, records = saved)
  expect_equal(protected$summary$temporary_duplicate_bytes, 0)
  expect_true(protected$archives$referenced[protected$archives$path == copy])
  expect_identical(protected$references$path, tmp)
  writeLines("damaged", saved)
  damaged <- revdep_cache_audit(root, records = saved)
  expect_equal(damaged$summary$record_errors, 1)
  expect_true(is.na(damaged$summary$temporary_duplicate_bytes))
  expect_true(all(is.na(damaged$archives$temporary_duplicate)))
})

test_that("the audit distinguishes version, binary compatibility and inspection errors", {
  root <- normalizePath(withr::local_tempdir())
  cache <- file.path(root, "data")
  local <- file.path(root, "repo")
  make_test_archive(cache, "source-cache/src/contrib", "Example", "1.9", "no")
  make_test_archive(
    cache,
    "binary-cache/src/contrib",
    "Example",
    "1.10",
    "yes",
    built = "R 2.1.0; wrong-platform; 2005-01-01; unix"
  )
  writeLines("truncated", file.path(cache, "Example_3.0.tar.gz"))
  make_test_archive(local, "src/contrib", "Example", "2.0", "no")
  tools::write_PACKAGES(file.path(local, "src", "contrib"), type = "source")
  offline <- revdep_cache_audit(cache)
  expect_identical(offline$summary$older, 1L)
  expect_identical(offline$summary$incompatible, 1L)
  expect_identical(offline$summary$archive_errors, 1L)
  a <- offline$archives
  expect_false(a$receipt_present[a$version == "1.10"])
  expect_identical(a$reference_version[a$version == "1.9"], "1.10")
  expect_true(is.na(a$older[a$version == "3.0"]))
  repos <- c(CRAN = paste0("file://", local))
  live <- revdep_cache_audit(cache, repos = repos, workers = 2)
  expect_identical(live$summary$older, 2L)
  expect_identical(live$archives$sha256, a$sha256)
  expect_error(
    revdep_cache_audit(cache, repos = paste0("file://", local)),
    "named"
  )
  expect_error(
    revdep_cache_audit(cache, repos = c(Missing = paste0(repos, "/absent"))),
    "Unavailable audit indexes: Missing"
  )
})

test_that("actual preparation checkpoints identify workspaces and pinned binaries", {
  root <- normalizePath(withr::local_tempdir())
  withr::local_envvar(c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "work"),
    CRANCACHE_DIR = file.path(root, "shared")
  ))
  subject <- file.path(root, "candidate")
  dir.create(subject)
  write_revdep_run_candidate(subject)
  repo <- file.path(root, "repo")
  make_installable_source_archive(repo, "SubjectPkg", "0.1", "no")
  make_installable_source_archive(
    repo,
    "TargetPkg",
    "1.0",
    "no",
    imports = "SubjectPkg"
  )
  tools::write_PACKAGES(file.path(repo, "src", "contrib"), type = "source")
  prepared <- revdep_prepare(subject, repos = c(CRAN = paste0("file://", repo)))
  expect_identical(prepared$summary$state, "ready")
  checkpoint <- prepared$evidence$checkpoint
  before <- tools::md5sum(checkpoint)
  dir.create(file.path(root, "work", "spare"))
  writeLines("old run", file.path(root, "work", "spare", "log"))
  audit <- revdep_cache_audit()
  expect_identical(before, tools::md5sum(checkpoint))
  expect_identical(audit$records$path, checkpoint)
  expect_equal(audit$summary$record_errors, 0)
  expect_identical(
    basename(audit$workspaces$path[!audit$workspaces$referenced]),
    "spare"
  )
  expect_true(any(audit$workspaces$referenced))
  pinned <- subset(audit$archives, grepl("/binary-cache/artifacts/", path))
  expect_equal(nrow(pinned), 1)
  expect_true(pinned$referenced)
  expect_true(pinned$compatible)
  expect_true(pinned$receipt_present)
  expect_equal(audit$summary$temporary_duplicate_bytes, 0)
})

test_that("a tar symlink can record its target size without carrying data", {
  root <- withr::local_tempdir()
  path <- make_test_archive(root, "cache", "Example", "1.0", "no")
  tar <- memDecompress(readBin(path, "raw", file.size(path)), "gzip")
  # Some Rhtslib binaries store the shared object's size in the link header.
  # Place it first so a reader that skips a payload misses DESCRIPTION.
  header <- raw(512L)
  header[1:13] <- charToRaw("Example/alias")
  header[125:135] <- charToRaw("00000010000")
  header[157] <- charToRaw("2")
  header[158:166] <- charToRaw("libfoo.so")
  header[149:156] <- charToRaw("        ")
  header[149:155] <- charToRaw(sprintf("%07o", sum(as.integer(header))))
  header[156] <- as.raw(0L)
  con <- gzfile(path, "wb")
  writeBin(c(header, tar), con)
  close(con)

  audit <- revdep_cache_audit(root)
  expect_identical(audit$archives$status, "ok")
})
