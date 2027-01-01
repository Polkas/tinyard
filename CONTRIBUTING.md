# Contributing to tinyard

For a bug report, include a minimal reproducible example, what you expected,
and your R and `tinytable` versions. Use synthetic data; do not share patient
records or confidential trial material. For a substantial change, discuss it
with the maintainers before opening a pull request.

## Making changes

- Read the [clinical tables overview](vignettes/clinical-tables.Rmd) and
  [S4 object model](inst/UML/UML_graph.md). Keep numeric analysis results
  separate from display and rendering: `ard_<x>()` computes, `tbl_<x>(ard)`
  only displays.
- Keep changes focused. Prefer base R and public `tinytable` APIs; do not
  add runtime dependencies.
- Update the relevant help in `man/` and add a focused `tinytest` regression
  test in `tests/tinytest/` when behaviour changes. For statistical changes,
  compare unrounded results against an independent calculation.
- For a rendering change, name the formats and readers you tested. File
  creation alone does not verify layout or pagination.

## Extending tinyard

Statistics and tests are registry entries, so most additions are a single
entry plus documentation and a parity test.

**Add a continuous statistic.** Append one `.ard_stat(name, label, fmt_fn,
fun)` entry to `.ard_continuous_stats` in `R/ard.R`; the list order is the
ARD row order. `fun(x, N, type)` receives the sorted non-missing values `x`,
the group record count `N`, and the `stats::quantile()` type, and returns one
number, or `NA_real_` when the statistic is undefined. `fmt_fn` is
`"integer"`, `"percent"`, or `"decimal"`, and `name` becomes a
`tbl_summary()` placeholder. Add the statistic to the base-R reference loop
in `tests/tinytest/test-ard.R` (tolerance `1e-10`), with edge cases such as
no values, one value, and values where it is undefined. Document it in
the roxygen2 help for `ard_continuous()`, `ard_summary()`, and
`tbl_summary()`.

**Add a hypothesis test.** Append one entry to `.tlg_tests` in
`R/hypothesis.R`: `list(fun, design, fixed, response, simulate)`, where `fun`
names the exported `stats` function, `design` is a key of `.tlg_test_designs`,
`fixed` holds options the ID pins, `response` is `"continuous"` or
`"categorical"`, and `simulate` says whether `simulate.p.value` with a `seed`
applies. Add a design to `.tlg_test_designs` only if no existing one fits; it
is a `function(value, group, options, fail)` that returns the data arguments
of the `stats` call. List the test ID in the roxygen2 help for the `test`
argument of `ard_summary()` and add a base-R parity test to `tests/tinytest/test-hypothesis.R` (tolerance `1e-10`).

**Add a new analysis.** Every analysis is a pair: `ard_<x>()` computes,
`tbl_<x>()` displays. The
[custom analyses vignette](vignettes/custom-analyses.Rmd) ("Write your own
ard and tbl functions") has a complete example to copy.

1. **`ard_<x>(data, by, ...)`** in `R/ard_<x>.R`. Compute one row of
   results per group and return `ard_custom(results, by = by, ...)`. Keep
   full precision (never `round()`), and give each statistic a `fmt_fn`
   (`"integer"`, `"decimal"`, `"percent"`, or `"pvalue"`).
2. **`tbl_<x>(ard, digits = ...)`** in `R/tbl_<x>.R`. Write the display
   `rows` and return `tbl_from_ard(ard, rows, by = ...)`. Only display
   here: never compute statistics. `digits` sets the decimals shown per
   row; `NA` uses the `fmt_fn` default (integer 0, decimal and percent 1,
   p-value 3).
3. **Tests** in `tests/tinytest/test-<x>.R`:
   - results match base R `stats` (tolerance `1e-10`);
   - invalid input gives a clear error;
   - missing values and empty groups are covered;
   - a saved and reloaded ARD (`write_ard_csv()`, `read_ard_csv()`)
     rebuilds the same table, and `trace_ard(tab)` links its cells to the
     ARD.

   Run one file with
   `Rscript -e 'pkgload::load_all(); tinytest::run_test_file("tests/tinytest/test-<x>.R")'`.
4. **Docs**: export both with roxygen2, link them with `@seealso`,
   regenerate `man/` and `NAMESPACE`, and add a `NEWS.md` bullet and a
   README entry.

For strata, joint groups, a reference arm, comparison columns, or an
Overall column, copy the closest built-in pair, such as
`ard_disposition()`/`tbl_disposition()`, and its helpers in `R/design.R`.

**Two table engines.** New builders use `tbl_from_ard()`, as do
`tbl_ancova()`, `tbl_model()`, `tbl_disposition()`, and
`tbl_person_time()`. An older engine builds tables directly with
`.new_tinyard()`; it is kept on purpose for `tbl_summary()`, whose verbs
(`add_overall()`, `add_n()`, `add_p()`, `{N}` headers) need its table
state, and still serves `tbl_ae()` and `tbl_lab_shift()`
(`R/tbl_safety.R`). Fix bugs there in place, but do not copy its helpers
into new code.

Packages built on `tinytable`, such as `modelsummary`, belong only in
`Suggests`; guard their use with `requireNamespace()`.

## Function documentation

Document package functions in their roxygen2 blocks in `R/`. For internal
helpers, describe the contract and use `@noRd` to keep it source-only.
Public functions can share a help topic with `@rdname`.

After editing the blocks, run `Rscript -e 'roxygen2::roxygenise()'` from the
package directory and include the generated `man/` and `NAMESPACE` changes.
Do not edit those files by hand. `roxygen2` is only needed to regenerate
documentation, not to install or use the package.

## Vignettes

Vignettes live in `vignettes/` and must build with only the suggested
`knitr` and `rmarkdown` packages. Examples use the shipped synthetic ADaM
datasets documented in `?adam` with standard CDISC variable names.
Regenerate them with `Rscript data-raw/adam.R`; never ship real
subject data.
Use these topic slugs when adding or updating vignettes:

| Slug | Scope |
| --- | --- |
| `clinical-tables` | Quick start |
| `table-gallery` | Worked table examples |
| `object-model` | Composed parts, immutable verbs, and renderer adapters |
| `custom-analyses` | Custom layouts with `tbl_from_ard()` |
| `ard-qc` | Analysis Results Data (ARD) and quality control |
| `hypothesis-tests` | Hypothesis tests |
| `safety-tables` | Adverse-event incidence and laboratory shifts |
| `tinytable-export` | Exporting via `tinytable` |
| `rtf-export` | Native RTF export |
| `gridify` | Page layouts with `flextable` and `gridify` |

The `object-model` vignette explains the design for users; keep detailed
class and method declarations in the installed UML. Locate it with
`system.file("UML", "UML_graph.md", package = "tinyard")`.

## README gallery

The [gallery script](data-raw/readme-figures.R) separates the table examples
and styling from image generation. Source it in R to inspect the tables
without writing images. To replace the README previews and GIF in
`man/figures/`, run from the repository root:

```sh
R CMD INSTALL .
Rscript data-raw/readme-figures.R
```

Image generation needs Chrome or Chromium and `ffmpeg` on `PATH`. The
script also checks the usual macOS app locations; set `CHROME` to the
browser executable if it is not detected. These tools are not package
dependencies.

## Building and checking

Install `tinytable` for runtime use, `tinytest` to run the optional tests, and
`knitr` and `rmarkdown` to build the vignettes. Building HTML vignettes also
requires Pandoc; reading the installed vignettes does not require these build
tools. From the package directory, build and check:

```sh
R CMD build .
R CMD check --no-manual tinyard_X.Y.Z.tar.gz
```

Before a CRAN release, run `R CMD check --as-cran` with every suggested
package installed, follow the
[CRAN Cookbook](https://contributor.r-project.org/cran-cookbook/).

Use the archive name printed by `R CMD build` if the version has changed.
Install that archive and run `vignette(package = "tinyard")` to verify that
the built vignettes are discoverable. In your pull request, summarize the
change and report the check result and any blockers.

Contributions are made under the project's GPL-3 license and are subject to
the [code of conduct](CODE_OF_CONDUCT.md).
