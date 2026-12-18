# tinyard <a href='https://github.com/Polkas/tinyard'><img src='man/figures/tinyard-logo.svg' align="right" width="200px" /></a>
[![R build status](https://github.com/Polkas/tinyard/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Polkas/tinyard/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/Polkas/tinyard/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Polkas/tinyard)

<p><strong>Clinical trial tables, backed by auditable results.</strong></p>

Clinical trial summaries from ADaM-style data, with unrounded numeric
Analysis Results Data (ARD) for independent quality control. The analysis
uses base R; `tinytable` renders the tables, and the native RTF exporter
needs no additional package.

`tinyard` extends the `tinytable` ecosystem with clinical summaries, safety
tables, and reusable numeric results. It offers a lightweight, minimal-
dependency alternative to heavier clinical reporting stacks such as
`gtsummary` and `cards`, while keeping analysis transparent and rendering
integrated with `tinytable`. It is not a drop-in replacement for their broader
feature sets.

Vincent Arel-Bundock, author of `tinytable`, has expressed enthusiasm for
`tinyard` and described it as an important project. This is a personal
message of encouragement, not a formal endorsement or shared maintenance.

<details>
<summary>Play the animated table gallery</summary>

![Three styled tables: demographics, treatment-emergent adverse events, and ALT shifts.](man/figures/readme-gallery.gif)

Build and save these tables using the [demographics vignette](vignettes/clinical-tables.Rmd#demographics-from-adsl)
and [safety vignette](vignettes/safety-tables.Rmd#save-the-readme-safety-tables).
The [gallery script](data-raw/readme-figures.R) reproduces the PNGs and GIF.

</details>

## Install from source

Requires R 4.1 or later. Install `tinytable` with
`install.packages("tinytable")`, then run `R CMD INSTALL .` from the
package directory.

## Quick start

Start with `adsl`, the synthetic subject-level dataset (`?adam`).
Compute the numeric ARD first, then build a display table from those same
results without recomputing them.

```r
library(tinyard)

itt <- adsl[adsl$ITTFL == "Y", ]

# Compute and inspect the unrounded Analysis Results Data (ARD) for QC.
demographics_analysis <- analyze_summary(itt,
  by = "TRT01A", include = c("AGE", "SEX", "BMIBL"),
  label = c(AGE = "Age (years)", SEX = "Sex", BMIBL = "BMI"),
  overall = TRUE, p = TRUE
)
demographics_ard <- demographics_analysis$ard
head(demographics_ard)

# Format the same results as a clinical table.
demographics_table <- tbl_from_analysis(demographics_analysis) |>
  add_title("Demographics")
demographics_table
```

![Styled demographics table with overall and treatment-arm summaries for age, sex, and BMI, plus p-values.](man/figures/readme-demographics.png)

To export the table, run this optional step. It writes both files to your
current working directory, replacing files with the same names, and prints
their full paths.

```r
rtf_path <- file.path(getwd(), "demographics.rtf")
html_path <- file.path(getwd(), "demographics.html")

as_rtf(demographics_table, rtf_path)
tinytable::save_tt(as_tinytable(demographics_table), html_path, overwrite = TRUE)
message("Saved:\n  ", rtf_path, "\n  ", html_path)
```

[Style and save the demographics table](vignettes/clinical-tables.Rmd#save-tables-and-ard).

Add display text with `add_title()`, `add_footnote()`, `modify_header()`,
and `modify_spanning_header()`; combine tables with `tbl_stack()`.
The numeric ARD is a plain data frame, not a `cards` or `cardx` object.
Use `compare_ard()` to report discrepancies against independently calculated
results.

## Analyze once, reuse the results

Save the whole analysis object, not just its `$ard`: rebuilding a table
also uses metadata such as group order and counts. Here the analysis also
precomputes non-missing counts and treatment differences.

```r
library(tinyard)

analysis <- analyze_summary(
  adsl[adsl$ITTFL == "Y", ],
  by = "TRT01A", include = c("AGE", "SEX"),
  label = c(AGE = "Age (years)", SEX = "Sex"),
  overall = TRUE, p = TRUE, n = TRUE, difference = TRUE,
  reference = "Placebo", conf.level = 0.95
)
path <- tempfile(fileext = ".rds")
saveRDS(analysis, path)
saved <- readRDS(path)
unlink(path)

tbl_from_analysis(saved)
tbl_from_analysis(saved, difference_digits = 2)
tbl_from_analysis(saved, include = "AGE",
  statistic = "{median} ({min}, {max})", digits = 1,
  overall = FALSE, p = FALSE, n = FALSE, difference = FALSE,
  missing = "no"
)

means <- subset(saved$ard,
  group_var %in% "TRT01A" & variable == "AGE" & stat_name == "mean"
)
barplot(means$stat_value, names.arg = means$group_level,
  ylab = "Mean age (years)"
)
```

For a one-off table, `tbl_summary()` and verbs such as `add_overall()`,
`add_p()`, and `add_difference()` are still supported. That workflow
retains eligible input records for follow-up computations. A saved analysis
contains no input records. In `analyze_summary()`, `n = TRUE`
computes a pooled non-missing count for each variable, even in an ungrouped
summary. `difference = TRUE` requires at least two groups and compares each
other group with one reference group, with confidence intervals.

In `tbl_from_analysis()`, `n` and `difference` default to `NULL` (show if
computed), and `FALSE` hides the corresponding column or columns. Pooled
summaries and tests can be hidden the same way. A display cannot request
results that were not computed. When showing contrasts, set
`difference_digits` to change their display precision without changing
numeric ARD; `NULL` uses the default formatting. These options apply only
to summary analyses. Stratified summaries remain outside this reuse
workflow. Aggregates can still disclose sensitive information, especially
in small groups; review them before sharing.

See the [ARD and QC guide](vignettes/ard-qc.Rmd#save-an-analysis-and-reuse-its-results)
for details.

## Render your own results

Builders cover common tables. For every other analysis, compute the results
yourself (base R or any package), store them as a flat numeric ARD, and
display them with `tbl_from_ard()`. This example computes ADAS-Cog
responders at Week 8 (LOCF, efficacy population) with Wilson 95% CIs:

```r
library(tinyard)

pop <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
  adqs$AVISIT == "Week 8" & adqs$ANL02FL == "Y", ]
arms <- levels(pop$TRT01P)
n <- as.vector(tapply(pop$CRIT1FL == "Y", pop$TRT01P, sum))
N <- as.vector(table(pop$TRT01P))
ci <- binom_interval(n, N, method = "wilson")

# One ARD row per arm and statistic, unrounded; percentages on a 0-100 scale.
ard <- data.frame(group_var = "TRT01P", group_level = rep(arms, each = 5L),
  strata_var = NA_character_, strata_level = NA_character_,
  variable = "CRIT1FL", variable_label = "ADAS-Cog improvement >= 4 points",
  context = "responder", stat_name = c("n", "N", "pct", "ci_low", "ci_high"),
  stat_label = "", stat_value = as.vector(rbind(n, N, 100 * ci$estimate,
    100 * ci$conf.low, 100 * ci$conf.high)),
  fmt_fn = c("integer", "integer", rep("percent", 3L)))

layout <- data.frame(variable = "CRIT1FL", context = "responder",
  label = c("Responders, n/N (%)", "95% CI (Wilson)"),
  template = c("{n}/{N} ({pct}%)", "({ci_low}, {ci_high})"), digits = 1L)
as_tinytable(tbl_from_ard(ard, layout, by = "TRT01P"))
```

The layout controls what is displayed, not what is calculated: the table
keeps the matched results at full precision in its `ard` for QC, and supports
the same display verbs and RTF export as other tables. A requested key that
does not exist is an error, never a silently blank cell. The
[custom analyses guide](vignettes/custom-analyses.Rmd) extends this example
with treatment differences and p-values in one table (using `cells` and
structural blanks), independent QC with `compare_ard()`, and common pitfalls.

## Safety and laboratory tables

`tbl_ae()` counts subjects with treatment-emergent adverse events by system
organ class and preferred term. `tbl_lab_shift()` summarizes transitions
from baseline to post-baseline categories. Both use the ADSL safety
population for denominators. See the [safety tables guide](vignettes/safety-tables.Rmd)
for the code and independent checks.

To reuse the results without the input records, use `analyze_ae()` or
`analyze_lab_shift()` with the same arguments as the corresponding table
builder, then pass the saved analysis to `tbl_from_analysis()`. The
[saved safety analysis example](vignettes/safety-tables.Rmd#save-and-reuse-a-safety-analysis)
uses the same counts for a table and a plot.

![Treatment-emergent adverse event table with arm denominators, bold system organ classes, and nested preferred terms.](man/figures/readme-safety.png)

[Style and save the adverse event and ALT shift tables](vignettes/safety-tables.Rmd#save-the-readme-safety-tables).

## More ADaM examples

The shipped data are synthetic and share subject IDs and treatment
assignments. The [Clinical tables and ARD vignette](vignettes/clinical-tables.Rmd)
shows which records to select and how to export the results.

| Dataset | Worked example |
|---|---|
| ADSL | [Demographics by treatment arm](vignettes/clinical-tables.Rmd#demographics-from-adsl) |
| ADAE | [Treatment-emergent adverse event incidence](vignettes/safety-tables.Rmd#adverse-event-incidence) |
| ADLB | [Baseline-to-post-baseline laboratory shifts](vignettes/safety-tables.Rmd#laboratory-shifts) |
| ADVS | [Blood pressure and change from baseline](vignettes/clinical-tables.Rmd#vital-signs-from-advs) |
| ADQS | [Cognitive score change and ANCOVA from analysis flags](vignettes/clinical-tables.Rmd#cognitive-scores-from-adqs) |
| ADEX | [Treatment duration and RTF export](vignettes/clinical-tables.Rmd#treatment-duration-from-adex) |

## ARD and rendering

At the ARD layer, `ard_categorical()` supports one observed stratum and
explicitly keyed record-count denominators. `binom_interval()` calculates
Wilson or exact binomial intervals; `ard_person_time()` calculates
exposure-adjusted event rates with exact Poisson limits from subject-level
follow-up. Paired t-tests and Wilcoxon signed-rank tests are available in
`add_p()` when you provide a pair identifier.

`as_tinytable()` returns a native `tinytable`, so it works with `tinytable`
verbs such as `tinytable::save_tt()` and with `tinytable`-based packages such
as `modelsummary`. Use `ard_model()` to extract numeric ARD from a
supported `lm()` or logistic `glm()` fit with base R only, and `ard_ancova()`
to compute covariate-adjusted LS means and treatment differences from an
ANCOVA. `ard_person_time()`, `ard_model()`, and `ard_ancova()` only compute
results; display them with `tbl_from_ard()`
([example](vignettes/clinical-tables.Rmd#adjusted-analysis-with-ancova)). With `flextable`
installed, `flextable::as_flextable()`
converts a table for `flextable` outputs and `gridify` page layouts.

## Learn more

Start with the [clinical tables overview](vignettes/clinical-tables.Rmd). The
installed guides are:

- `clinical-tables`: quick start and the parts of a result.
- `object-model`: composed parts, copy-returning verbs, and renderer adapters.
- `custom-analyses`: compute any analysis yourself and display it with `tbl_from_ard()`.
- `ard-qc`: reuse a saved analysis and reconcile numeric ARD against an independent calculation.
- `hypothesis-tests`: choose tests and compare p-values with base R.
- `safety-tables`: adverse-event incidence and laboratory shifts.
- `tinytable-export`: customize, style, and save with `tinytable`.
- `rtf-export`: page and column layout for native RTF.
- `gridify`: paged outputs with `flextable` and `gridify`.

After installing a package archive built with vignettes (see the
[build instructions](CONTRIBUTING.md)), run:

```r
vignette("clinical-tables", package = "tinyard")
vignette("custom-analyses", package = "tinyard")
vignette(package = "tinyard")  # List all installed vignettes
browseVignettes("tinyard")     # Browse them as HTML
```

[Contributing](CONTRIBUTING.md) · [Code of conduct](CODE_OF_CONDUCT.md) ·
[S4 object model](inst/UML/UML_graph.md)
