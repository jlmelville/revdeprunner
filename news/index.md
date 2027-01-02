# Changelog

## revdeprunner 0.0.0.9000

- After each successful source build and binary verification,
  [`revdep_prepare()`](https://jlmelville.github.io/revdeprunner/reference/revdep_prepare.md)
  saves the package checkpoint and removes the staged archives and
  verification library. It keeps the logs, cached archives and files
  from failed attempts.

- [`revdep_cache_audit()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_audit.md)
  measures storage, identifies duplicate package archives and older
  versions, and shows references from saved work. It leaves files in
  place.

- [`revdep_cache_prune()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune.md)
  previews removal of duplicate temporary archives. Explicit removal
  with `dry_run = FALSE` rechecks both copies and saved references
  before deleting files.

- [`revdep_cache_prune_sources()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune_sources.md)
  previews cleanup of whole private source repositories. It checks each
  retained copy and replaces the indexes when removal is requested.

- Archive inspection now accepts tar symlinks whose headers record the
  size of the target, as found in some `Rhtslib` binaries.

- **Recreate saved plans and preparations after upgrading.** Earlier
  checkpoints remain on disk. Automatic binary reuse now requires
  matching build inputs, including hard dependencies. Explicitly
  supplied external cache directories are trusted. Different source
  archives for the same version can coexist.

- Planning stops if a target repository index is unavailable, reports
  dependency-only outages and follows the selected release when
  repositories disagree. Preparation explains an empty cohort and
  rejects inconsistent plan details.

- Comparisons detect changes to which files you can execute and verify
  copied checkouts and staged archives. A second writer to the same
  workspace stops before recovery. Named retries limit library
  restoration, namespace checks and archive staging to the packages
  needed for the requested pairs.

- Results identify the candidate and log root, and count shared errors
  and added test failure locations.

- Use `target_repos` in planning or preparation to include named
  Bioconductor target repositories. Plans report the repository
  supplying each target.

- `result$test_failures` reports changed testthat locations and both log
  paths when one side passes and the other fails, as well as when both
  fail. Existing checkpoints retain their original diagnostics.

- `revdep_check(retry_targets = ...)` retries named pairs in their own
  checkpoint. Results link per-side library inventories and record
  explicit user Makevars overrides.

- Comparisons report side durations and accept `prior_timings` to flag a
  tight one-worker budget.

- [`revdep_plan()`](https://jlmelville.github.io/revdeprunner/reference/revdep_plan.md)
  and
  [`revdep_prepare()`](https://jlmelville.github.io/revdeprunner/reference/revdep_prepare.md)
  accept `recursive_packages` with `recursive = TRUE` to check all
  direct reverse dependencies plus the named recursive-only packages
  across snapshots.

- Preparation reuses the validated plan’s dependency graph during setup
  and can build from checksum-matched source archives in configured
  caches.

- The automatic comparison worker timeout allows at least 30 minutes
  when a selected compiled target has no recorded preparation build
  time.

- Printed plans report the additional unique packages and source builds
  from selected recursive targets compared with the direct-only plan.

- Preparation retries reuse previously downloaded source archives when
  their checksum and archive metadata match the frozen plan.

- Plans explain overlapping target and dependency-root workloads in
  `workload`. Preparation returns cumulative subprocess timings in
  `timings` and shows slow builds and selected-target build references
  when printed or run verbosely. Both summaries explain why comparison
  still builds selected targets from source on each old/new side.

- Cached preparation skips unchanged intermediate checkpoint writes.
  Record identities encode repeated metadata more efficiently while
  retaining their existing format. Verbose progress shows validation
  timings, processed cache entries, and the active comparison side,
  check stage, elapsed time, and log path.

- Incomplete comparisons retain a bounded runner error excerpt when
  per-side check details are missing. Integration test failures include
  this evidence before cleanup.

- Locally built binaries retain their known platform when R omits it
  from `Built`, including packages declaring `NeedsCompilation: yes`
  without installed native code. Archive validation failures now include
  the underlying metadata diagnostic.

- Preparation and comparison now support macOS alongside Linux,
  including native `.tgz` binaries, Homebrew and CRAN-style cache
  layouts, and resumable checks. Locally built pure-R binaries retain
  explicit platform identity; unlabeled external binaries are rebuilt
  rather than assigned to the host. Failed subject installation on Apple
  Silicon stops comparison and remains retryable.

- Preparation avoids revalidating unchanged repository metadata at every
  package checkpoint. Plan admission also avoids duplicate validation,
  while saved plans and reports remain fully validated.

- Comparisons restart interrupted subject installations in a fresh
  workspace, preserving preparation and leaving abandoned installation
  locks behind. Missing R-version display metadata no longer hides check
  problems in R-devel comparisons.

- Preparation isolates each installation attempt so abandoned R
  installation locks cannot block retry. Completed installations remain
  available to subsequent packages.

- Saved preparation uses adopted binary artifacts even after their
  original external cache directories are removed. Verbose preparation
  shows active log paths, budgets, and elapsed time.

- Preparation now saves each completed package and retains immutable
  binaries across removal of working libraries and historical logs.
  Readiness includes a fresh-process namespace load check. Download and
  released-subject installation failures return actionable preparation
  problems.

- Interrupted and timed-out comparisons resume unfinished targets while
  retaining complete pairs, including changed results.
  `repeat_checks = TRUE` repeats both sides after environmental repairs.

- Preparation and comparison timeouts are configurable without
  discarding compatible completed work. `verbose = TRUE` shows progress,
  and `result$changes` exposes added and removed check problems.

- Planning includes candidate hard dependencies and version constraints.
  Preparation counts include unique selected targets, and installation
  ordering uses only hard dependency edges.

- Saved state uses updated dependency and comparison identities. After
  updating, create a new plan and call
  [`revdep_prepare()`](https://jlmelville.github.io/revdeprunner/reference/revdep_prepare.md)
  again; compatible cached binaries remain eligible for reuse.
