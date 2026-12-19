# Preview or empty reviewed source repositories

Retire complete CRAN or Bioconductor source repositories from an idle,
private crancache. Supply one reviewed pair for every source archive.
There is no automatic selection of repositories or replacement copies.

## Usage

``` r
revdep_cache_prune_sources(
  audit,
  pairs,
  dry_run = TRUE,
  workers = 1L,
  verbose = FALSE
)
```

## Arguments

- audit:

  A trusted
  [`revdep_cache_audit()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_audit.md)
  result covering the private caches, retained copies and relevant saved
  work.

- pairs:

  A nonempty data frame with character columns `path` (archive to
  remove) and `duplicate_of` (archive to keep), using exact paths from
  `audit$archives`. A retained path can serve multiple copies. Choose it
  outside all selected repositories, even if the audit picked a
  different path as the first copy of that hash.

- dry_run:

  If `TRUE` (the default), leave the repositories unchanged. Set to
  `FALSE` to remove the reviewed sources and reset their indexes.

- workers:

  Number of processes for hashing and reading archives. The default is
  sequential. Use multiple workers in a terminal R session on Linux or
  macOS with sufficient memory and disk bandwidth.

- verbose:

  Show progress messages.

## Value

A `revdep_cache_prune` report as in
[`revdep_cache_prune()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune.md),
with a count of `repositories` in `summary` and a `repository` column in
`files`. Byte estimates include archives only.

## Details

Only select trusted, retired `R-crancache/cran/src/contrib` or
`R-crancache/bioc/src/contrib` directories. Keep all caches idle. No
locks are taken. External scripts and unsaved work can still depend on
these exact paths. The current crancache is excluded when detected.

Both modes check all pairs against the audit and fresh SHA-256 hashes,
reread saved records and check each repository against its four indexes.
An incomplete selection, extra entry, reference to a selected archive or
missing match stops the whole request before removal.

Removal replaces each directory with a checked empty repository before
deleting the old files. The parent cache and binary repositories stay in
place. A failure during removal can leave earlier repositories empty.
Inspect any reported backup directory before retrying with a new audit.

## Examples

``` r
if (FALSE) { # \dontrun{
old <- "/path/to/retired/R-crancache/cran/src/contrib"
audit <- revdep_cache_audit(c(old, "/path/to/retained/cache"))
pairs <- subset(audit$archives, dirname(path) == old,
  select = c(path, duplicate_of)
)
# Review every retained path before continuing.
revdep_cache_prune_sources(audit, pairs)
} # }
```
