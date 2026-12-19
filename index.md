# revdeprunner

Check how changes to your R package affect packages that depend on it.
`revdeprunner` compares reverse dependencies against the released
version and your development checkout using
[`revdepcheck`](https://github.com/r-lib/revdepcheck), with reusable
package binaries and resumable runs. Supports Linux and macOS.

## Installation

Install from GitHub using [pak](https://pak.r-lib.org/):

``` r

pak::pak("jlmelville/revdeprunner", dependencies = TRUE)
```

If needed, install pak first with `install.packages("pak")`. You also
need the compilers and system libraries required by the packages being
checked; `revdeprunner` reports missing prerequisites but does not
install operating-system packages. On macOS, install Apple’s Command
Line Tools and, for packages containing Fortran, a compiler compatible
with your R installation. See the [R macOS toolchain
guidance](https://mac.r-project.org/tools/) and [platform
details](https://jlmelville.github.io/revdeprunner/articles/configuration.html#platforms).

## Quick start

To try the workflow on a single deliberate failure, use the [two-package
local
example](https://jlmelville.github.io/revdeprunner/articles/configuration.html#try-a-comparison-with-two-local-packages).

**1. Plan.** Preview which packages will be checked and how many need
building.

``` r

library(revdeprunner)

package <- "/path/to/development/package"
plan <- revdep_plan(package)

plan
plan$targets[plan$targets$selected, c("package", "version", "role")]
```

By default, this selects direct CRAN reverse dependencies. Planning does
not download, build, or check packages. Use `plan$workload` to see which
targets and dependency roots contribute the largest overlapping
workloads. Use `plan$requirements` to inspect the unique selected
targets and dependencies that need preparation, including their system
requirements.

The dependency count in `plan$targets` excludes the target. The target
row in `plan$workload` includes it. Check
`plan$summary$baseline_repository` and `plan$summary$failed_indexes`
before proceeding. If no targets were found, stop here.

Save the plan outside the checkout so it won’t change the candidate
fingerprint.

``` r

history <- tools::R_user_dir("revdeprunner", "data")
dir.create(history, recursive = TRUE, showWarnings = FALSE)
saveRDS(plan, file.path(history, "revdep-plan.rds"))
```

**2. Prepare.** Reload the saved plan to use the reviewed targets and
repository snapshot. Automatic reuse requires a matching local build
record for the binary, its source checksum and its hard dependencies.
The first preparation after upgrading may rebuild packages. Supplying an
external `cache` path explicitly trusts compatible binaries from that
directory.

``` r

library(revdeprunner)

history <- tools::R_user_dir("revdeprunner", "data")
plan <- readRDS(file.path(history, "revdep-plan.rds"))
prepared <- revdep_prepare(plan, verbose = TRUE)

prepared
prepared$problems
head(prepared$timings)
```

If `prepared$problems` has rows, resolve them before checking (see
[retrying](#retrying) below). Use `verbose = TRUE` to follow preparation
and comparison progress; the default is silent. Progress includes
validation timings, processed cache entries, and the active comparison
package, old/new side, check stage, elapsed time, and log path.
Preparation prints active log paths and the process budget before each
installation, then elapsed time when it finishes. You can inspect those
logs while a long build is still running. Printing `prepared` shows
cumulative recorded preparation timings and slow builds, including
historical attempts on resumed runs. Dependency binaries are reused in
comparison, but each selected target is checked from source on both
old/new sides and compiles again when needed. Preparation build timings
are reference measurements, not estimates of remaining check time.

**3. Check.** Compare the released and development versions:

``` r

if (nrow(prepared$problems) == 0L) {
  result <- revdep_check(prepared, verbose = TRUE)

  result
  result$results
  result$changes
  result$test_failures
  result$diagnostics
}
```

**Success means the stock comparison found no new problems among the
requested pairs.** Both sides can still have an ERROR. Check
`result$summary$shared_errors` and `result$summary$added_test_failures`
even on success. A test that moved can appear at a new location.

`result$results` lists each package as `unchanged`, `changed`,
`incomplete`, or `not_checked`. Review added and removed errors,
warnings, and notes in `result$changes` and differing testthat failure
locations in `result$test_failures`. A passing test log on one side lets
the runner identify failures on the other. Missing reports can leave the
table empty even when a check failed. Use `result$diagnostics` to
investigate incomplete checks before treating the run as complete. When
per-side results are missing, diagnostics retain a bounded runner error
excerpt alongside the process logs referenced in `result$evidence$logs`.
Resolve relative log paths from `result$evidence$run_root`.

Save a comparison outside the checkout with
`saveRDS(result, file.path(history, "comparison.rds"))`. You can read it
later with [`readRDS()`](https://rdrr.io/r/base/readRDS.html) even if
the logs have been removed. Before sharing a result, review its local
paths and any Makevars contents in `result$evidence$makevars`.

## Retrying

Preparation failures appear in `prepared$problems`, with diagnostic
excerpts and log paths. After fixing a prerequisite, repeat
`prepared <- revdep_prepare(plan)` to reuse completed work.

Repeat `revdep_check(prepared)` with the same development checkout to
resume unfinished targets and reuse completed comparisons, including
changed results. After repairing a system library, use
`revdep_check(prepared, repeat_checks = TRUE)` to repeat both sides of
every comparison. For a paired retry of specific targets, pass their
names in `retry_targets`. The retry checks only the packages those pairs
need and keeps a separate checkpoint. To refresh repository metadata and
package versions, create a new plan and prepare it again.

## More options

Use `max_recursive` to include up to 20 additional recursive reverse
dependencies while keeping all direct targets. Set `sample_seed` to
choose a reproducible sample.

``` r

plan <- revdep_plan(package, recursive = TRUE, max_recursive = 20, sample_seed = 42)
```

For a given package and repository snapshot, the same seed and limit
select the same targets. A fresh snapshot can select different targets
even with the same seed. Reuse the saved plan to keep the reviewed
selection.

To check all direct reverse dependencies of rnndescent plus HDStIM on
each fresh snapshot:

``` r

plan <- revdep_plan("~/dev/rnndescent", recursive = TRUE, recursive_packages = "HDStIM")
result <- revdep_check(revdep_prepare(plan))
```

## Inspect storage

Run
[`revdep_cache_audit()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_audit.md)
on idle caches. It measures disk use, compares local versions and checks
archive contents without modifying files. Large caches can take several
minutes.

``` r

audit <- revdep_cache_audit(verbose = TRUE)
audit
head(audit$storage)
subset(audit$archives, temporary_duplicate, select = c(path, duplicate_of))
```

The temporary estimate excludes files covered by recorded references.
Keep both copies when a saved preparation needs a pinned archive and the
repository index needs its own copy. See
[`?revdep_cache_audit`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_audit.md)
to include historical workspaces, saved plans or live repository
versions.

### Preview temporary file removal

``` r

preview <- revdep_cache_prune(audit)
preview
head(preview$files)
```

Review the temporary `path` and the retained `duplicate_of` in each
pair. Both files must still match the audited hash. The preview checks
current records and reports skipped files. Other scripts or unsaved work
may still need the temporary paths.

To permanently remove eligible copies, keep the caches idle and run
`revdep_cache_prune(audit, dry_run = FALSE)` with the same audit. It
rechecks the pairs and leaves directories in place. Check the returned
`files` table for any skips or failures.

### Preview cleanup of a retired source repository

Use
[`revdep_cache_prune_sources()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune_sources.md)
only when a completed run no longer needs its private crancache. Audit
the old cache, retained copies and relevant saved work together. Supply
a data frame with one `path` to remove and one `duplicate_of` path to
keep per source archive. Review each match, especially when the audit
placed the first copy in the repository being retired. See
[`?revdep_cache_prune_sources`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune_sources.md)
for an example.

The default preview checks every archive and all four indexes. With
`dry_run = FALSE`, each selected source repository is replaced with an
empty, indexed repository. Keep the caches idle throughout. Binary
repositories and other parts of the cache stay in place.

## Further reading

See [configuration and
troubleshooting](https://jlmelville.github.io/revdeprunner/articles/configuration.html)
for cache locations, repository options, and unavailable dependencies.
The [function
reference](https://jlmelville.github.io/revdeprunner/reference/index.html)
covers arguments and return values; it is also available in R through
[`?revdep_plan`](https://jlmelville.github.io/revdeprunner/reference/revdep_plan.md),
[`?revdep_prepare`](https://jlmelville.github.io/revdeprunner/reference/revdep_prepare.md),
and
[`?revdep_check`](https://jlmelville.github.io/revdeprunner/reference/revdep_check.md).

For contributors,
[ARCHITECTURE.md](https://github.com/jlmelville/revdeprunner/blob/main/ARCHITECTURE.md)
maps source files, state ownership, recovery, and validation boundaries.

## License

Licensed under the [GNU General Public License, version
3](https://jlmelville.github.io/revdeprunner/LICENSE.md) or any later
version.
