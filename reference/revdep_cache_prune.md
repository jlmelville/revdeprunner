# Preview or remove duplicate temporary package archives

Recheck the temporary duplicates from a cache audit. The default preview
leaves all files in place. Use the same audit for review and removal.

## Usage

``` r
revdep_cache_prune(
  audit = revdep_cache_audit(workers = workers, verbose = verbose),
  dry_run = TRUE,
  workers = 1L,
  verbose = FALSE
)
```

## Arguments

- audit:

  A complete, trusted
  [`revdep_cache_audit()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_audit.md)
  result. By default run an offline audit of the standard directories.
  Pass a saved audit to reuse its scan scope, records and list of
  candidate paths.

- dry_run:

  If `TRUE` (the default), report what would be removed. Set to `FALSE`
  to permanently remove eligible temporary files.

- workers:

  Number of processes for hashing and reading archives. The default is
  sequential. Use multiple workers in a terminal R session on Linux or
  macOS with sufficient memory and disk bandwidth.

- verbose:

  Show progress messages.

## Value

A `revdep_cache_prune` list with a `summary` of counts and allocated
bytes and a `files` table. Each row gives the candidate `path`, retained
`duplicate_of`, audited hash and allocation, a `status` (`would_remove`,
`removed`, `skipped` or `failed`) and a `reason` for skips or failures.
Byte totals estimate space from file allocations.

## Details

Use only on idle caches. Include relevant saved plans and results in the
audit. References from other scripts or unsaved work may be invisible.
The function does not lock directories or running R sessions.

Both modes rediscover checkpoints, reread the audit's records and
inspect the candidate archives and their non-temporary matches on disk.
Both files must still have the audited SHA-256 digest. A newly
referenced path, a hard-linked candidate, a symbolic link or a missing
match is skipped. An unreadable record stops the operation before any
removal. Only named files are removed, never entire directories. Removal
is permanent and a partial run cannot be rolled back.

## See also

[`revdep_cache_prune_sources()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune_sources.md)
for whole source repositories.

## Examples

``` r
if (FALSE) { # \dontrun{
audit <- revdep_cache_audit()
preview <- revdep_cache_prune(audit)
preview
head(preview$files)
} # }
```
