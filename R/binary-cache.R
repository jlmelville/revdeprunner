runner_binary_cache_contrib_path <- function(data_root) {
  file.path(data_root, "binary-cache", "src", "contrib")
}

runner_binary_cache_contrib <- function(path_plan) {
  validate_runtime_root_plan(path_plan)
  file.path(runtime_role_path(path_plan, "binary-cache"), "src", "contrib")
}

publish_binary_cache_artifact <- function(
  source_path,
  artifact,
  path_plan,
  archive_name = basename(source_path)
) {
  validate_artifact_identity(artifact)
  if (!identical(artifact$archive_type, "binary")) {
    stop(
      "Only binary artifacts can be published to the runner cache.",
      call. = FALSE
    )
  }
  source_path <- normalize_artifact_path(source_path, path_plan)
  archive_name <- validate_package_archive_name(archive_name)
  validate_package_archive(source_path, artifact, archive_name)
  pinned <- pin_cache_artifact(
    source_path,
    binary_cache_artifact_path(artifact, path_plan, archive_name),
    artifact,
    archive_name
  )

  publish_cache_index(pinned, artifact, runner_binary_cache_contrib(path_plan))
}

binary_cache_artifact_path <- function(artifact, path_plan, archive_name) {
  file.path(
    runtime_role_path(path_plan, "binary-cache"),
    "artifacts",
    artifact$sha256,
    archive_name
  )
}

validate_binary_cache_artifact <- function(cache_path, artifact, path_plan) {
  cache_path <- normalize_artifact_path(cache_path, path_plan)
  expected <- binary_cache_artifact_path(
    artifact,
    path_plan,
    basename(cache_path)
  )
  if (!identical(cache_path, expected)) {
    stop("Binary cache publication path is invalid.", call. = FALSE)
  }
  validate_package_archive(cache_path, artifact, basename(cache_path))
  invisible(cache_path)
}

# Only a successful local build can create a receipt. Copying an archive from
# a provider into the runner cache confers no evidence about its build inputs.
binary_receipt_path <- function(data_root, sha) {
  file.path(data_root, "binary-cache", "receipts", paste0(sha, ".rds"))
}

write_binary_receipt <- function(data_root, sha, key, acquisition) {
  source <- acquisition$artifact$sha256
  receipt <- list(
    binary = sha,
    inputs = revdep_request_id(list(key, source)),
    source = source,
    md5 = acquisition$expected_md5
  )
  write_revdep_checkpoint(receipt, binary_receipt_path(data_root, sha))
}

matches_binary_receipt <- function(data_root, sha, key, md5) {
  if (is.na(key)) {
    return(FALSE)
  }
  path <- binary_receipt_path(data_root, sha)
  if (!file.exists(path)) {
    return(FALSE)
  }
  receipt <- tryCatch(
    readRDS(path),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  is.list(receipt) &&
    identical(receipt$binary, sha) &&
    identical(receipt$inputs, revdep_request_id(list(key, receipt$source))) &&
    identical(receipt$md5, md5) &&
    is.character(receipt$source) &&
    length(receipt$source) == 1L &&
    grepl("^[a-f0-9]{64}$", receipt$source)
}

binary_source_inputs <- function(requests, packages) {
  rows <- match(requests$package, packages$Package)
  requests$expected_md5 <- vapply(
    rows,
    function(i) source_acquisition_md5(packages[i, , drop = FALSE]),
    character(1L)
  )
  requests
}

binary_build_graph <- function(sources, discovered, cohort, snapshot, lane) {
  baseline <- revdep_plan_baseline(cohort$package, snapshot)
  rows <- rbind(
    sources[c("package", "version", "expected_md5")],
    data.frame(
      package = cohort$package,
      version = baseline$Version,
      expected_md5 = source_acquisition_md5(baseline)
    )
  )
  edges <- installation_edges(discovered, baseline)
  edges <- edges[
    edges$from_package %in% rows$package & edges$dependency %in% rows$package,
    ,
    drop = FALSE
  ]
  list(
    subject = cohort$package,
    lane = revdep_preparation_environment(lane),
    versions = stats::setNames(rows$version, rows$package),
    checksums = stats::setNames(rows$expected_md5, rows$package),
    dependencies = split(edges$dependency, edges$from_package),
    edges = edges
  )
}

binary_build_key <- function(graph, package, built) {
  dependencies <- sort(
    as.character(graph$dependencies[[package]]),
    method = "radix"
  )
  hashes <- built[dependencies]
  checksum <- graph$checksums[[package]]
  if (is.na(checksum) || anyNA(hashes)) {
    return(NA_character_)
  }
  revdep_request_id(list(
    "binary-inputs/v1",
    graph$lane,
    package,
    graph$versions[[package]],
    checksum,
    hashes
  ))
}
