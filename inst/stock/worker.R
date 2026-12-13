# One stock writer. The parent may read progress while this connection commits.
args <- commandArgs(TRUE)
checkout <- args[[1L]]
options(repos = c(CRAN = args[[2L]]), BioC_mirror = args[[3L]])
env <- revdepcheck::revdep_env_vars()
ns <- asNamespace("revdepcheck")
invisible(DBI::dbExecute(get("db", ns)(checkout), "PRAGMA busy_timeout = 5000"))
if (identical(get("db_metadata_get", ns)(checkout, "todo"), "install")) {
  get("revdep_install", ns)(
    checkout,
    quiet = FALSE,
    env = env,
    bioc = FALSE,
    cran = FALSE
  )

  # Pinned stock can warn and continue after failed installation on Apple
  # Silicon. Leave the installation retryable and keep it out of comparisons.
  subject <- read.dcf(file.path(checkout, "DESCRIPTION"), fields = "Package")[[
    1L
  ]]
  for (side in c("old", "new")) {
    description <- file.path(
      get("dir_find", ns)(checkout, side),
      subject,
      "DESCRIPTION"
    )
    if (!file.exists(description)) {
      get("db_metadata_set", ns)(checkout, "todo", "install")
      stop(paste("Stock subject installation failed:", side, subject))
    }
  }
}
revdepcheck::revdep_check(
  checkout,
  quiet = TRUE,
  timeout = as.difftime(as.numeric(args[[4L]]), units = "secs"),
  num_workers = 1L,
  bioc = FALSE,
  cran = FALSE,
  env = env
)
