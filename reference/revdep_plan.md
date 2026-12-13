# Plan a reverse-dependency check

Discover reverse dependencies and estimate the preparation work without
downloading, building, or checking packages. Direct reverse dependencies
are always selected. Recursive-strong-only targets are opt-in and can be
selected by name or limited with a reproducible sample.

## Usage

``` r
revdep_plan(
  package,
  recursive = FALSE,
  max_recursive = NULL,
  sample_seed = NULL,
  cache = NULL,
  repos = NULL,
  recursive_packages = NULL,
  target_repos = NULL
)
```

## Arguments

- package:

  Path to the development package checkout.

- recursive:

  Include recursive strong reverse dependencies as candidates.

- max_recursive:

  Optional maximum number of recursive-only targets to select. All
  direct targets remain selected.

- sample_seed:

  Optional non-negative integer used to choose a different recursive
  sample with `max_recursive`. Repeating a seed reproduces the sample
  for the same package and repository snapshot.

- cache:

  Cache directories to inspect for compatible binaries and source
  archives matching the frozen repository checksum. `NULL` uses the
  ordinary `crancache` directory and the current runner-managed binary
  and source caches when they exist. Automatic binary reuse needs a
  local build record matching the frozen source checksum, the build
  environment and the hard dependencies used for installation. Explicit
  paths replace default discovery and trust compatible external binaries
  even without such records. Binaries in the runner's data directory
  always need a matching record. Use
  [`character()`](https://rdrr.io/r/base/character.html) to skip
  provider directories.

- repos:

  Named source repository base URLs. `NULL` combines the configured
  repositories with the standard Bioconductor repositories. An explicit
  value is used exactly. When a named `CRAN` repository is present,
  reverse targets default to CRAN. All repositories supply dependencies.

- recursive_packages:

  Optional character vector of exact, case-sensitive recursive-only
  package names. With `recursive = TRUE`, all direct targets and exactly
  these additional packages are selected. Use
  [`character()`](https://rdrr.io/r/base/character.html) for no
  additional packages. Each name must be a recursive-only candidate in
  the current snapshot. Incompatible with `max_recursive` and
  `sample_seed`.

- target_repos:

  Names in `repos` to search for reverse dependencies. For example,
  `c("CRAN", "BioCsoft")` includes Bioconductor software. When included,
  CRAN keeps priority for duplicate target names. Other ties follow
  `repos` order. With no named CRAN, all repositories are searched by
  default.

## Value

A `revdep_plan` list with `summary`, `targets`, `requirements`,
`unavailable`, `repository_alternates`, and `workload` tables.
Per-target requirement counts overlap; use `summary` for totals over
unique selected targets and their installation dependencies in
`requirements`. Declared system requirements are metadata clues, not a
platform-readiness check. Repository-unavailable `Suggests` remain in
`unavailable`, but do not enter preparation requirements.
`summary$baseline_repository` identifies the released subject's origin.
`summary$failed_indexes` lists inaccessible dependency-only indexes. An
inaccessible target index stops planning. A complete search with no
targets returns an empty plan that you can inspect.

## Details

`workload` explains the selected targets and their direct dependency
roots. Its columns are `target`, `relationship`, `root`, `requirements`,
`native_requirements`, and `source_builds`. Rows with
`relationship = "target"` count the target itself and its installation
dependencies. Other rows count a direct dependency root and its
reachable installation dependencies, using the same frozen dependency
policy. Base packages, the supplied subject, and unavailable packages do
not count as preparation requirements. Counts overlap across roots and
targets; they are not estimates of packages saved by dropping a
dependency. Native counts mean packages declaring
`NeedsCompilation: yes`; source-build counts reflect cache availability
at planning time. `targets$preparation_requirements` counts the target's
dependencies. The corresponding target row of `workload` also counts the
target itself.

Preparation creates reusable dependency binaries. Comparison still runs
source checks of each selected target against both released and
development versions of the subject, including target compilation when
needed.

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- revdep_plan("/path/to/package")
plan$summary

sampled <- revdep_plan(
  "/path/to/package",
  recursive = TRUE,
  max_recursive = 20
)
sampled$targets
} # }
```
