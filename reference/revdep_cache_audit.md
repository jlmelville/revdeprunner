# Inspect cache storage and saved reverse-dependency work

Measure disk use and find identical archives, older package versions and
workspace references. This read-only operation does not prepare
packages, take workspace locks, create missing directories or remove
files.

## Usage

``` r
revdep_cache_audit(
  paths = NULL,
  records = character(),
  repos = NULL,
  workers = 1L,
  verbose = FALSE
)
```

## Arguments

- paths:

  Directories to scan recursively. The default scans the existing data
  and run directories described in
  [`revdep_prepare()`](https://jlmelville.github.io/revdeprunner/reference/revdep_prepare.md)
  and the ordinary crancache if available. Explicit paths replace these
  defaults. Nested and repeated paths count once. Supply only trusted
  trees containing runner checkpoints. The audit reads matching RDS
  files under `checkpoints/`.

- records:

  Additional trusted RDS files containing saved plans, preparations,
  comparisons or checkpoints. The audit never follows paths from records
  to expand the scan.

- repos:

  Named source repository URLs as in
  [`revdep_plan()`](https://jlmelville.github.io/revdeprunner/reference/revdep_plan.md).
  By default compare versions offline against the newest observed
  version per package. Supply repositories to compare against the first
  offering each package.

- workers:

  Number of processes for hashing and reading archives. The default is
  sequential. Use multiple workers in a terminal R session on Linux or
  macOS with sufficient memory and disk bandwidth.

- verbose:

  Show progress messages.

## Value

A `revdep_cache_audit` list with the following tables.

- `summary` gives totals. `duplicate_bytes` counts extra copies by
  SHA-256. `temporary_duplicate_bytes` is the subset in temporary
  directories with a readable non-temporary match and no observed file
  or directory reference. It is unknown if a record could not be read.
  These estimates overlap.

- `storage` counts regular files and allocated bytes by root and first
  subdirectory. Hard-linked files share one allocation. Directory blocks
  and symbolic links inside the roots are excluded.

- `archives` lists file paths, sizes, hashes, package metadata,
  inspection status and error, `duplicate_of`, `temporary`,
  `referenced`, and version comparisons (`reference_version`, `older`).
  `compatible` checks a binary's R major/minor and platform.
  `receipt_present` records whether a managed binary's receipt was found
  in the scan. Neither verifies build inputs. Unknown or inapplicable
  checks are `NA`. `temporary_duplicate` identifies the rows in the
  temporary estimate.

- `records` lists formats and read errors. `references` links each
  record to observed paths by kind (archive, provider, workspace,
  checkpoint).

- `workspaces` lists directories under the run root or a `runs`
  directory, their allocated bytes, newest file modification time and
  whether any inspected record names that workspace or a directory
  within it.

## Details

Run on idle caches. Checking archive contents can take minutes.
Inspection covers package-version filenames ending in .tar.gz, .tar.xz,
.tar.bz2, .tgz or .zip, including pak's platform suffix. Other files
count toward storage only. Temporary directories are `tmp`, `temp` or R
session directories (`Rtmp...`) below a scan root. Archive references
include files beneath recorded provider and workspace paths. A path can
have a distinct role even when its contents are duplicated. For example,
the repository index and a pinned binary can contain the same bytes. Old
versions may support frozen plans. References are best effort,
especially for historical formats. Missing references do not establish
that a file or workspace can be discarded.

## See also

[`revdep_cache_prune()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune.md)
for temporary duplicates and
[`revdep_cache_prune_sources()`](https://jlmelville.github.io/revdeprunner/reference/revdep_cache_prune_sources.md)
for retired source repositories.

## Examples

``` r
if (FALSE) { # \dontrun{
audit <- revdep_cache_audit()
audit$storage
subset(audit$archives, temporary_duplicate)
subset(audit$workspaces, !referenced)
} # }
```
