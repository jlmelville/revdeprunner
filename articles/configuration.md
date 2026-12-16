# Configuration and troubleshooting

For installation and the plan–prepare–check workflow, see the [quick
start](https://jlmelville.github.io/revdeprunner/index.html#quick-start).
The examples below use the `package`, `plan`, and `prepared` objects
from that workflow.

## Platforms

The workflow supports Linux and macOS. Windows execution is unsupported.
Missing dependencies are built from the frozen source repositories, even
when R normally installs CRAN binaries. On macOS, install Apple’s
Command Line Tools (`xcode-select --install`), a Fortran compiler
compatible with your R installation when packages need it, and
package-specific system libraries. Follow the [R macOS toolchain
guidance](https://mac.r-project.org/tools/); avoid mixing compiled
packages and libraries from incompatible R distributions or
architectures.

The stock adapter follows R’s package type. Source-type R, including
Homebrew R on macOS, uses crancache’s source-style binary cache. CRAN
framework R uses its native `bin/macosx/...` binary repository alongside
the frozen source repository. The runner’s durable cache is independent
of those layouts. Locally built binaries carry platform-specific names
in durable storage; the adapter uses ordinary `Package_version.tgz`
names in native macOS repositories. An external pure-R binary without
platform metadata or a platform-bearing filename is inspected but
rebuilt from source. Compiled binaries always need matching platform
evidence.

Initial local validation used Apple Silicon, macOS 26.7.1, and Homebrew
R 4.6.1 (`aarch64-apple-darwin25.6.0`) with source package type. The CI
matrix includes CRAN release R on Apple Silicon and Intel macOS 15, plus
Linux release, oldrel-1, and devel. CRAN framework R and Intel were not
exercised in that local validation; configured CI jobs require their own
passing runs. Older macOS releases and large reverse-dependency cohorts
are outside that validation evidence.

### `stringi` and ICU on Homebrew

When `stringi` builds from source,
`revdep_prepare(plan, verbose = TRUE)` prints the path to
`build.stdout.log`. A bundled build prints a line like this one.

``` text
Using the ICU 74 bundle that comes with 'stringi'
```

The bundle version depends on the `stringi` release. A preceding
`pkg-config` check for `icu-i18n` and `icu-uc` that ends in `no` means
`pkg-config` did not find ICU. Homebrew’s ICU is keg-only, so its
metadata can be outside the default search path. See the [Homebrew ICU
formula](https://formulae.brew.sh/formula/icu4c%4079).

To use an installed Homebrew ICU, prepend its `lib/pkgconfig` directory
to `PKG_CONFIG_PATH` in the shell that will launch Homebrew R. If you
use a versioned formula, substitute its installed name for `icu4c`.

``` sh
icu_pc="$(brew --prefix icu4c)/lib/pkgconfig"
export PKG_CONFIG_PATH="$icu_pc${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
pkg-config --modversion icu-i18n icu-uc
```

Once both lines show the intended ICU version, launch Homebrew R from
that shell and run preparation. The `stringi` configure summary in the
new build log should show `ICU_FOUND=1`. The resulting binary uses
Homebrew’s ICU at runtime and can use a different version of the Unicode
data. See the [stringi build
documentation](https://stringi.gagolewski.com/install.html).

This setting takes effect on the next source build. If the runner
already has a bundled `stringi` binary, use fresh `REVDEP_RUNNER_DATA`
and `REVDEP_RUNNER_RUNS` directories and create a plan with
`cache = character()`. That starts a fresh preparation and rebuilds its
dependencies from source.

## Selecting packages and repositories

To list the packages selected by a plan:

``` r

plan$targets[plan$targets$selected, ]
```

`plan$targets` also includes unselected recursive candidates. Use
`recursive = TRUE` to include recursive strong reverse dependencies, and
`max_recursive` to limit the additional targets. For a given package and
repository snapshot, the same `sample_seed` and `max_recursive`
reproduce the selected targets. A refreshed snapshot can select
different packages with the same seed. Save the plan to repeat a check
with the original selection.

To keep the same indirect packages across fresh snapshots, set
`recursive = TRUE` and pass their exact names in `recursive_packages`,
for example `recursive_packages = "HDStIM"` for rnndescent. Use this
option without `max_recursive` or `sample_seed`. If a name is absent or
is no longer recursive-only, planning reports the name so you can update
the request.

All direct targets remain selected. Preparation totals count each
selected target or required dependency once, even when a target is also
another target’s dependency.

By default, reverse dependencies come from CRAN, and their requirements
can also come from the standard Bioconductor repositories. To use
alternative repositories, pass a named vector of source repository URLs
as `repos` to
[`revdep_plan()`](https://jlmelville.github.io/revdeprunner/reference/revdep_plan.md).
An explicit `repos` replaces the defaults. When it contains a repository
named `CRAN`, that is the default target repository. With other names,
the default searches all configured repositories. Use `target_repos` to
select the exact repositories for discovery. All configured repositories
still supply installation dependencies.

``` r

plan <- revdep_plan(package, target_repos = c("CRAN", "BioCsoft"))
table(plan$targets$repository[plan$targets$selected])
```

To include Bioconductor experiments, workflows, or books, include their
configured names too, such as `BioCexp`, `BioCworkflows`, and
`BioCbooks`. CRAN keeps priority for duplicate target names when it is
included. Other ties follow the configured repository order.

## Unavailable dependencies and preparation failures

Inspect `plan$unavailable` for packages missing from the repositories.
Missing packages required by `Depends`, `Imports`, or `LinkingTo` block
preparation; packages needed only by `Suggests` do not. Available
suggested packages are prepared for checking. A failure to prepare one
remains a problem that must be resolved before comparison, but does not
block installing the package that suggests it.

Preparation continues with independent packages after a failure or
timeout and marks dependent packages as blocked. Check
`prepared$problems` for diagnostics and log paths, fix the prerequisite,
then repeat the same preparation call.

Download failures and failures to install the released subject also
appear in `prepared$problems`. They stop the current preparation attempt
while retaining its frozen plan and recorded successes. Retry the same
call after fixing the reported cause. Invalid metadata or inconsistent
artifacts still raise errors.

`revdep_prepare(package)` combines planning and preparation and reuses
its first matching saved plan on subsequent calls. To refresh repository
metadata and versions explicitly:

``` r

plan <- revdep_plan(package)
prepared <- revdep_prepare(plan)
```

The plan includes hard dependencies from both the released subject and
the candidate checkout. If you edit candidate `Depends`, `Imports`, or
`LinkingTo`, including version constraints, create a new plan and
prepare it again. Unsatisfied constraints produce an error identifying
the required and selected versions. Ordinary source edits can reuse
preparation.

## Resuming checks and adjusting timeouts

After interruption or timeout, repeat `revdep_check(prepared)` to resume
unfinished targets. Completed baseline/candidate pairs are retained,
including changed results; an interrupted pair may run both sides again.
Keep the run directory while resuming an unfinished comparison.

If a target needs more time, increase the worker budget. The overall
process budget includes subject installation and all target checks, and
defaults to two hours:

``` r

result <- revdep_check(
  prepared,
  worker_timeout_seconds = 1800,
  process_timeout_seconds = 14400,
  verbose = TRUE
)
```

Changing these budgets retains completed work. The automatic worker
budget is at least ten minutes and grows with recorded target build
times. A requested target that declares compilation and has no
successful build timing raises the minimum to thirty minutes. This can
happen when preparation reuses a binary and comparison compiles the
target from source. Preparation has its own `timeout_seconds` argument,
defaulting to 1800 seconds for each build, install, or loadability
subprocess.

Use `result$changes` to read added and removed errors, warnings, and
notes. These details are saved with the result and remain inspectable
after comparison logs are removed. An `unchanged` outcome means stock
found no new problems; it can still have removed problems in `changes`.

Inspect `result$test_failures` for added and removed testthat locations.
The runner compares recognizable failure headers with the other side’s
passing test log or recognizable failures. If either report is missing,
the pair contributes no locations. Review `result$changes` as well. When
both checks fail, locations can change even if stock reports
`unchanged`.

The table survives checkpoint reuse. Keep the run directory to open the
logs. To refresh an older result that only compared shared errors, use a
named retry or `repeat_checks = TRUE`.

After repairing an external library or compiler setting, retry just the
affected packages.

``` r

retry <- revdep_check(
  prepared,
  retry_targets = c("BioM2", "miloR"),
  verbose = TRUE
)
retry$results
retry$timings[, c("package", "side", "library_log")]
retry$evidence$makevars
```

The retry has its own workspace and checkpoint. When a full-cohort
checkpoint exists, the retry retains a copy at
`retry$evidence$original_checkpoint`. Keep the original workspace for
its logs. Calling `revdep_check(prepared)` resumes or reuses the full
cohort as usual. Packages outside the retry appear as `not_checked` in
its result.

The stock library logs list the private libraries and package versions
for each side. To apply a user Makevars file, set `R_MAKEVARS_USER`
before the retry. The runner uses a copy and records the source path and
contents. A Makevars include using `$(HOME)` resolves under the worker’s
private home. The side’s `00install.out` shows the compiler command
used.

Repeat the same named call to resume it. For a further repair, add
`repeat_checks = TRUE` to rerun both sides and retain the prior
checkpoint. Without `retry_targets`, a forced repeat checks the whole
cohort. Named retries reuse the frozen binaries. If a repair requires
changing a dependency version in `prepared$plan$requirements`, create
and prepare a fresh plan.

For planning, `result$timings` gives the observed seconds for each old
and new side. Supply it as `prior_timings` for another comparison, or
use an external table with character `package`, `version`, and `side`
columns and numeric `seconds`. Use one row per package version and side.
Named retries use observations from their own or the original checkpoint
when available.

``` r

result <- revdep_check(
  prepared,
  prior_timings = previous_result$timings,
  verbose = TRUE
)
```

The runner compares cumulative observed time for matching pending sides
with the overall budget before launching the stock process. It reports
coverage and the longest side, and warns if those observations alone
consume the budget. The stock runner uses one worker. Setup takes
additional time, and timings collected with concurrent workers measure
cumulative work. Elapsed time can vary with machine load, the tools, and
the environment.

Preparation tests each package’s namespace in a fresh R process. Before
comparison the runner restores missing packages and repeats the load
checks. For a named retry this work covers the requested targets, their
dependencies and the packages needed by both versions of the subject. A
fresh process catches load failures even if the namespace is already
loaded in your session. It cannot test every compiled function or detect
every system change.

Binary reuse requires the same R major/minor version, platform,
architecture and OS tag. Completed comparison reuse also requires the
same full R version. A patch upgrade can therefore reuse binaries while
starting new checks.

## Storage and caches

The runner stores data in two directories outside your package checkout.

- Set `REVDEP_RUNNER_DATA` to choose where to store package caches and
  saved preparation and comparison checkpoints.
- Set `REVDEP_RUNNER_RUNS` to choose where to store working libraries,
  comparison databases, checkouts, and logs.

To see the default paths on your machine, run these commands.

``` r

tools::R_user_dir("revdeprunner", "data")
tools::R_user_dir("revdeprunner", "cache")
```

On macOS these defaults are beneath `~/Library/Application Support` and
`~/Library/Caches`. The durable data path can contain spaces. Use a run
directory without spaces: pinned crancache’s file-URL handling does not
support spaces in its working repository paths. Runtime paths are
resolved to their physical locations, so `/var` and `/private/var`
aliases refer to the same identity.

Set the environment variables before planning or preparing to use
different locations:

``` r

Sys.setenv(
  REVDEP_RUNNER_DATA = "/path/to/runner-data",
  REVDEP_RUNNER_RUNS = "/path/to/runner-runs"
)
```

By default, planning and preparation inspect the ordinary `crancache`
directory and the runner’s binary and source caches. When a package
needs building, preparation can copy a source archive from a configured
cache if it matches the frozen repository checksum. Automatic binary
reuse requires the runner’s build record to match the binary, repository
source checksum, R environment and hard dependencies used for
installation. A missing checksum or changed dependency can cause a
rebuild even when the package version is unchanged.

Explicit `cache` paths replace default discovery. Only specify external
directories whose compatible binaries you trust without a local build
record. Binaries in the runner’s data directory still require a matching
record, even if you supply a parent directory.

``` r

plan <- revdep_plan(package, cache = c("/path/to/cache-a", "/path/to/cache-b"))
```

External cache directories must be separate from the runner’s data and
run directories and your package checkout. The runner’s own current
source and binary caches are exceptions. Use `cache = character()` to
skip provider directories. Preparation retries can still reuse verified
downloads in the runner’s data directory. Comparison may download
missing sources for binary hits. Use `verbose = TRUE` to see which ones.

Keep both root settings stable while resuming. A second writer to the
same workspace stops with the busy checkpoint path. Wait for the active
invocation to finish and retry. After an interrupted forced repeat, the
message gives the previous checkpoint path. An ordinary call resumes the
unfinished attempt.

Successful preparation is checkpointed package by package, with binaries
retained under immutable content-addressed paths in the data directory.
Removing working libraries or historical preparation logs does not
discard those binaries; the next preparation call reconstructs what it
needs.

Back up both directories if you need to preserve an unfinished
comparison and its evidence. Completed comparison results can be reused
from their checkpoint without the old comparison workspace. Binaries and
checkpoints are not guaranteed to work on a different machine or R
installation.

## Try a comparison with two local packages

Run this example in a fresh R session with `revdeprunner`, its
comparison tools and `withr` installed. It uses a temporary file
repository. The only reverse dependency, `ConsumerPkg`, expects
`ValuePkg::value()` to return 42. The development checkout returns 43.

``` r

library(revdeprunner)

root <- tempfile("local-comparison-")
contrib <- file.path(root, "repo", "src", "contrib")
dir.create(contrib, recursive = TRUE)
make_package <- function(name, extra = character()) {
  path <- file.path(root, name)
  dir.create(file.path(path, "R"), recursive = TRUE)
  writeLines(
    c(
      paste("Package:", name),
      "Version: 1.0",
      "Title: Local Comparison Example",
      "Description: A small example for a local reverse dependency check.",
      "Author: Example Author",
      "Maintainer: Example Author <author@example.org>",
      "License: GPL-3",
      extra
    ),
    file.path(path, "DESCRIPTION")
  )
  writeLines("export(value)", file.path(path, "NAMESPACE"))
  path
}

subject <- make_package("ValuePkg")
code <- file.path(subject, "R", "value.R")
writeLines("value <- function() 42", code)
consumer <- make_package("ConsumerPkg", "Imports: ValuePkg")
writeLines(
  "value <- function() ValuePkg::value()",
  file.path(consumer, "R", "value.R")
)
dir.create(file.path(consumer, "tests"))
writeLines(
  "stopifnot(ConsumerPkg::value() == 42)",
  file.path(consumer, "tests", "value.R")
)

withr::with_dir(root, {
  for (name in c("ValuePkg", "ConsumerPkg")) {
    archive <- file.path(contrib, paste0(name, "_1.0.tar.gz"))
    utils::tar(archive, name, compression = "gzip", tar = "internal")
  }
})
tools::write_PACKAGES(contrib, type = "source")
writeLines("value <- function() 43", code)
repos <- c(CRAN = paste0("file://", file.path(root, "repo")))
result <- withr::with_envvar(
  c(
    REVDEP_RUNNER_DATA = file.path(root, "data"),
    REVDEP_RUNNER_RUNS = file.path(root, "runs")
  ),
  {
    plan <- revdep_plan(subject, repos = repos, cache = character())
    prepared <- revdep_prepare(plan)
    if (nrow(prepared$problems)) {
      stop(prepared$problems$diagnostic_excerpt[1])
    }
    revdep_check(prepared)
  }
)
result$results[, c("package", "old_status", "new_status", "outcome")]
result$changes
```

Look for a new ERROR and a `changed` outcome for `ConsumerPkg`. Both
versions of `ValuePkg` are labelled 1.0. The repository archive provides
the release and the checkout provides the candidate. The temporary files
and logs last for this R session.
