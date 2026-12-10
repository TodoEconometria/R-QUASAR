## Resubmission

This is a resubmission. In the previous round the reviewer asked that example
code not be wrapped in `\dontrun{}` where it can actually run. In response I have:

* Unwrapped the executable examples that run in a few seconds (e.g. `qsr_search`),
  removing the network-dependent line from them.
* Replaced `\dontrun{}` with `\donttest{}`, guarded by `requireNamespace()`, for
  examples that need a Suggested package or network access (e.g. the World Bank
  path of `qsr_fetch`, and `qsr_table`).
* Kept `\dontrun{}` only for examples that cannot run on CRAN -- those needing an
  API key, external software ('Spark', 'Python'), an interactive session, or
  local files. Each remaining `\dontrun{}` is justified in the "Examples"
  section below.

## Submission summary

**rquasar** reads survey microdata in the formats used by statistical offices,
produces design-based survey estimates (building on 'survey'), poverty (FGT) and
inequality (Gini, Theil, Atkinson) measures with design-based standard errors,
and publication tables. It includes a small 'Rust' backend (via 'extendr' and
'Polars') that filters, groups and converts large delimited files to Parquet in
bounded memory.

## Test environments

* Local: Windows 11 x64, R 4.6.1 (ucrt), rustc/cargo 1.97.1. `R CMD check
  --as-cran` on this tarball: 0 errors, 0 warnings, 1 note (new submission).
* GitHub Actions on the current commit: Ubuntu (R-release and R-devel) and
  Windows (R-release), all passing.
* win-builder (R-release and R-devel) and R-hub (Ubuntu release/clang) passed on
  the previous revision. The only change since is example wrapping
  (`\dontrun` -> `\donttest`), which does not affect compilation.

## R CMD check results

0 errors | 0 warnings | 1 note

* checking CRAN incoming feasibility ... NOTE
  Maintainer: 'Juan Marcelo Gutierrez Miranda <info@todoeconometria.com>'
  New submission

The installed size is 44.0 Mb, of which 42.4 Mb is the compiled 'Rust' library
in `libs/` (the 'Polars' backend). The source tarball is 9.86 MB; most of it is
the vendored crates in `src/rust/vendor.tar.xz`, required for offline
compilation as described in "Using Rust in CRAN packages". The vendored set was
filtered to the platforms CRAN builds on, with tests, benchmarks, documentation,
test data and all prebuilt binaries removed, and only the 'Polars' features the
package uses enabled.

On CRAN's incoming checks the overall check time may exceed 10 minutes; this is
dominated by compiling the vendored 'Rust'/'Polars' sources at install time (the
check steps themselves are fast: examples, tests and vignettes each run in under
a minute). This was discussed in the previous round and the package was moved to
the manual inspection queue.

## Rust

* `SystemRequirements: Cargo (Rust's package manager), rustc >= 1.82, xz`. The
  minimum version is the real one required by the vendored crates and was
  tested with rustc 1.82 on Linux.
* `configure`/`configure.win` check that `cargo` and `rustc` are present and
  meet the minimum version; otherwise they stop with an explanatory message and
  never try to install a toolchain. They report the versions found.
* All crates are vendored (`src/rust/vendor.tar.xz`) and compiled with
  `cargo build -j 2 --offline --locked`. No network access is used during
  installation, and `CARGO_HOME` points to a temporary directory inside the
  build tree, so nothing is written to `~/.cargo`.
* Installation time: about 12 minutes on Windows (2 jobs) and about 6 minutes
  on Linux with 2 CPUs.
* Authorship and copyright of the 181 vendored crates are listed in
  `inst/AUTHORS` and acknowledged in `Authors@R` (role "cph") and the
  `Copyright` field. All crate licences are compatible with GPL (>= 3).
* At run time the package uses at most two threads unless the user raises the
  limit with `options(rquasar.threads = )`, and never more than
  `OMP_THREAD_LIMIT`.

## Downstream dependencies

There are currently no reverse dependencies (new package).
