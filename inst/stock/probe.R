# Runs in the selected R installation, isolated from the parent's libraries.
args <- commandArgs(TRUE)
request <- readRDS(args[[1L]])
packages <- request$packages
missing <- packages[
  !vapply(packages, requireNamespace, logical(1L), quietly = TRUE)
]
if (length(missing)) {
  stop("Missing stock packages: ", paste(missing, collapse = ", "))
}
ns <- asNamespace("revdepcheck")
supported <- vapply(
  request$internals,
  exists,
  logical(1L),
  envir = ns,
  inherits = FALSE
)
if (any(!supported)) {
  stop(
    "Unsupported stock internal API: ",
    paste(request$internals[!supported], collapse = ", ")
  )
}
provenance <- data.frame(
  package = packages,
  version = vapply(
    packages,
    function(p) as.character(utils::packageVersion(p)),
    character(1L)
  ),
  remote_sha = vapply(
    packages,
    function(p) {
      sha <- utils::packageDescription(p)[["RemoteSha"]]
      if (length(sha) != 1L || is.na(sha) || !nzchar(sha)) {
        NA_character_
      } else {
        sha
      }
    },
    character(1L)
  ),
  row.names = NULL
)
options(repos = c(CRAN = args[[3L]]), BioC_mirror = args[[4L]])
deps <- get("deps_opts", ns)
dependencies <- lapply(request$targets, function(target) {
  sort(
    deps(target, exclude = request$runner_supplied)$package,
    method = "radix"
  )
})
names(dependencies) <- request$targets
saveRDS(
  list(
    provenance = provenance,
    dependencies = dependencies,
    tempdir = normalizePath(tempdir(), winslash = "/", mustWork = TRUE)
  ),
  args[[2L]]
)
