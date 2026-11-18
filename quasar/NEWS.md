# rquasar (development version)

## Bug fixes

* `qsr_panel(sources = )` now finds the datasets: `qsr_data(df, name = )` (and
  therefore `qsr_read(name = )`) keeps each named dataset in the context store
  that `sources` reads. Before, nothing wrote that store, so `sources` never
  found a dataset and only warned. An unknown name now stops with the list of
  available ones.
* `qsr_report()` no longer fails when the context holds a model without a
  coefficient table (e.g. a tree from `qsr_ml()`): such models are left out of
  the models section, which names them, instead of breaking `modelsummary`.

# rquasar 0.1.0

First public release and first CRAN submission.

## Poverty and inequality

* New **`qsr_poverty()`** estimates the Foster-Greer-Thorbecke family from a
  complex survey design: headcount (`alpha = 0`), poverty gap (`alpha = 1`) and
  severity (`alpha = 2`), with a poverty line that is one number, a column (a
  line per household, year or region) or a vector, by domain (`by =`), with
  design-based standard errors and confidence intervals on the design degrees
  of freedom.
* New **`qsr_inequality()`** estimates the Gini coefficient, the Theil T and
  Theil L (mean log deviation) indices and, optionally, the Atkinson index, by
  domain, with linearization (influence-function) standard errors.
* Both accept Taylor designs (`qsr_svydesign()`, `survey::svydesign()`) and
  replicate-weight designs (`survey::svrepdesign()`). Point estimates and
  standard errors are tested against the 'convey' package and agree to 1e-10
  (FGT 0/1/2, Gini, Theil T/L and Atkinson, overall, by domain and with
  jackknife replicate weights). Difference: Theil and Atkinson leave out
  incomes <= 0 with a warning, where 'convey' stops with an error.

## Changes for CRAN

* At most two threads by default: Polars (`POLARS_MAX_THREADS`, set when the
  package loads unless already set), the isolated subprocess, `data.table`,
  `ranger` and `xgboost` follow the option `rquasar.threads` (default 2) and
  never exceed `OMP_THREAD_LIMIT`.
* `qsr_config()` no longer calls `set.seed()`; `random_seed` now defaults to
  `NULL`. `qsr_ml()` and `qsr_cv()` (new `seed` argument) seed only for the
  duration of the call and restore the user's `.Random.seed`.
* Informative tables (`qsr_compare()`, `qsr_search()`, the review table of
  `qsr_normalize_text()`) are emitted as messages, so they can be silenced;
  `qsr_config()` no longer prints the context.
* Examples run on the bundled `qsr_survey` data and temporary files instead of
  being wrapped in `\dontrun{}`; only examples that need a network, an API key
  or an external service keep it. Every exported function documents its return
  value (including the `rust_*` wrappers and `qsr_guide()`, which now returns
  the guide invisibly).

## Breaking changes

* **Default output locations moved out of the working directory.** To avoid
  writing to the user's current directory (and to close a cache-poisoning
  vector), these now default to `tempdir()` or `tools::R_user_dir()`:
  * `qsr_table()`, `qsr_plot()`, `qsr_report()` — `output_dir`
  * `qsr_deploy()` — `path`
  * `qsr_decision_log()` — `log_file`
  * the `qsr_fetch()` / `qsr_download()` cache

  Pass an explicit path to restore the previous behaviour, e.g.
  `qsr_table(output_dir = "outputs/tables")`.

## Features

* **Design-based survey inference.** New **`qsr_svydesign()`** declares a complex
  survey design (strata, clusters/PSUs, FPC) wrapping [survey::svydesign()], and
  **`qsr_tabulate()` gains `se = TRUE`** — returning design-based standard errors,
  confidence intervals and design effects (Taylor linearization via
  [survey::svyby()]/svymean) instead of point estimates only. **`qsr_model()`
  gains `design =`** for [survey::svyglm()] fits (a design-based LPM/GLM). This
  is what turns a weighted headline number into an estimate with a CI you can put
  in a paper. Point estimates and SEs are validated to match `survey::` exactly.
* **Calibrated survey intervals and subpopulations.** `qsr_tabulate(se = TRUE)`
  now builds confidence intervals on the design degrees of freedom (`t`, via
  `survey::degf()`), and for `stat = "prop"` uses a logit (Rao-Scott) transform so
  the interval stays inside `[0, 1]` and is asymmetric near 0/1 — where survey
  prevalences live. New **`domain =`** argument estimates a subpopulation with the
  correct full-design variance (via `subset()`). **`qsr_svydesign(repweights=)`**
  builds a replicate-weight design (`survey::svrepdesign()`; BRR/jackknife/
  bootstrap/Fay), consumed identically by `qsr_tabulate()`/`qsr_model()`.
* **`qsr_na()`** recodes survey missing that base R misses — sentinel values
  (99, -9), numeric ranges, blank/placeholder strings and any still-tagged
  SPSS/Stata user-missing — to `NA`.
* **`qsr_codebook()`** generates a data appendix from a dataset: per variable its
  label, type, missing rate, cardinality and value labels (from haven-labelled
  columns) or numeric range.
* **`qsr_read_layout()`** applies an INE-style record layout (EPA/EPF "diseño de
  registro" spreadsheet) to a fixed-width data file: names, field positions,
  types, implied decimals and both variable and **value** labels (parsed from the
  layout's code tables) come from the layout, so a raw fixed-width `.txt` reads as
  a named, typed, labelled data.frame (`haven::as_factor()` gives labelled
  factors).
* **`qsr_write()` writes dBase `.dbf`**, and **`qsr_write_fwf()`** writes the
  fixed-width (positional) format — the write half of `qsr_read_fwf()`, closing
  the read/write round trip across every supported family.
* **`qsr_write()` — the write half of `qsr_read()`.** Exports a data.frame to the
  format implied by the extension: CSV, Parquet, SPSS (`.sav`), Stata (`.dta`),
  SAS transport (`.xpt`), Excel (`.xlsx`), JSON/NDJSON, Arrow/Feather, and native
  RDS/RData. `.sas7bdat` is refused with a helpful message (no open writer). This
  closes the read/write round trip across all supported families.
* **`qsr_read(labels = "factor")`** converts SPSS/Stata/SAS *labelled* columns to
  factors carrying their value labels, so survey categories read as words, not
  codes (default `"keep"` is unchanged and backward-compatible).
* **`qsr_fast_filter()`, `qsr_fast_sort()`, `qsr_fast_summary()` now accept
  Parquet** inputs (columnar read + in-memory op), matching `qsr_fast_group()`.

* **`qsr_model()` now accepts `weights`** (a column name or a numeric vector) for weighted regression -- essential for survey microdata (the elevation factor). Unweighted calls are unchanged.

* **`qsr_read()` now reads SPSS (`.sav`, `.zsav`, `.por`), Stata (`.dta`) and SAS (`.sas7bdat`, `.xpt`), plus Excel (`.xlsx`, `.xls`) and dBase (`.dbf`)
  files** (via haven, already in Suggests), auto-detected from the extension.
  These are the native formats of survey microdata (EPA/ENAHO/EH), so the survey
  workflow no longer needs a separate import step. `columns` and `n_rows` are
  pushed to haven's `col_select` / `n_max`.
* **`qsr_read()` also reads modern interchange and native R formats**:
  JSON / NDJSON (`.json`, `.ndjson`, `.jsonl`, via jsonlite), Arrow / Feather IPC
  (`.arrow`, `.feather`, `.ipc`, via arrow) and native R (`.rds`, and
  `.rdata`/`.rda` — the first data.frame in the container is loaded). RDS/RData
  let an analyst resume a session from a saved data.frame with the same
  `qsr_read()` call; JSON must be an array of flat objects (or NDJSON), and a
  nested/non-tabular payload aborts with a clear message.
* **New `qsr_read_fwf()`** reads fixed-width (positional) files — the format of
  classic survey record layouts (INE "diseño de registro"). Fields are given by
  `positions` (start-end pairs) or `widths`, with explicit `encoding`
  (`latin1`/`cp850`/`utf8`) for old survey files.
* **New `qsr_tabulate()`** — weighted survey tabulation. Computes weighted
  counts, proportions, means or sums by group, applying the survey weight
  (auto-detected from common names: `factor`, `factorel`, `weight`, `fexp`, …).
  This turns raw survey microdata into population estimates (tasa de paro,
  millones de personas, participación por grupo) in one call.

* `qsr_survey`: a bundled, fully synthetic household-survey dataset (shaped like
  ENAHO / Encuesta de Hogares, with no real observations) so every survey tool
  can be shown on runnable, self-contained data. See `?qsr_survey`.
* Vignettes for *Getting Started*, *From Survey Microdata to Publication
  Tables*, *Fast Data with the Rust Backend*, *Complex Survey Designs*, and
  *Setup: Installation, Requirements, and AI*.
* AI helpers (`qsr_ai_review()`, `qsr_ai_classify()`, `qsr_ai_flag()`) support a
  **local Ollama backend** via `provider = "ollama"` in addition to Anthropic
  Claude: no API key, and the data never leaves the machine.
* `qsr_read()` handles real-world delimited files: a `delim` argument for any
  field separator (e.g. `"|"`, `";"`, tab) and an `encoding` argument that
  transcodes non-UTF-8 sources (e.g. `"latin1"`) to UTF-8 on the fly, preserving
  accents. For CSV, `columns` is now a genuine **projection pushdown** to the
  Polars scan, so wide files read only the columns you ask for.
* `qsr_sink_parquet()`: stream a very large delimited file straight to Parquet
  using the Polars streaming engine, in bounded memory. Convert tens of
  gigabytes to columnar Parquet on a laptop, then read/query it at speed. Honours
  `delim`, `encoding` and `columns` (projection pushed to the scan).

## Security

* `qsr_report()` now escapes `title` and `author` before they are written into
  the generated R Markdown / LaTeX, preventing code injection through those
  arguments.
* Archive extraction (`qsr_download()`, `qsr_load_folder()`) rejects path
  traversal and caps the uncompressed size and entry count (zip-bomb guard).
* Caches are read/written under `tools::R_user_dir()` and validated after
  `readRDS()`.

## Bug fixes

* `qsr_fast_group()` now accepts **Parquet** inputs (previously it scanned any
  file as CSV and failed on `.parquet`). Parquet files are read columnar and
  aggregated in memory; CSV keeps the streaming Rust path.
* `qsr_read(columns = ...)` now returns the requested columns; the argument was
  previously ignored.
* Raised the in-process/subprocess threshold from 10 MB to 128 MB so medium
  files are not slowed down by subprocess startup.
