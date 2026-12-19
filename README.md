# tinyard <a href='https://github.com/Polkas/tinyard'><img src='man/figures/tinyard-logo.svg' align="right" width="200px" /></a>
[![R build status](https://github.com/Polkas/tinyard/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Polkas/tinyard/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/Polkas/tinyard/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Polkas/tinyard)

<p><strong>Clinical trial tables, backed by auditable results.</strong></p>

Clinical trial summaries from ADaM-style data, with unrounded numeric
Analysis Results Data (ARD) for independent quality control. The analysis
uses base R; `tinytable` renders the tables, and the native RTF exporter
needs no additional package.

tinyard’s flat ARD schema shares concepts with CDISC ARS, but is not an ARS implementation and does not claim conformance.
If there is demand, a future version may add an optional export to the
ARS v1.0 model, derived from the existing ARD without changing its schema.

`tinyard` extends the `tinytable` ecosystem with clinical summaries, safety
tables, and reusable numeric results. It offers a lightweight, minimal-
dependency alternative to heavier clinical reporting stacks such as
`gtsummary` and `cards`, while keeping analysis transparent and rendering
integrated with `tinytable`. It is not a drop-in replacement for their broader
feature sets.

Vincent Arel-Bundock, author of `tinytable`, has expressed enthusiasm for
`tinyard` and described it as an important project. This is only a personal message of encouragement.

<details>
<summary>Play the animated table gallery</summary>

![Four styled tables: demographics, blood pressure by treatment-by-sex groups and parameter-by-visit strata, treatment-emergent adverse events, and ALT shifts.](man/figures/readme-gallery.gif)

Build and save these tables using the [demographics vignette](https://polkas.github.io/tinyard/articles/clinical-tables.html#demographics-from-adsl)
and [safety vignette](https://polkas.github.io/tinyard/articles/safety-tables.html#save-the-readme-safety-tables).
The [gallery script](https://github.com/Polkas/tinyard/blob/main/data-raw/readme-figures.R) reproduces the PNGs and GIF,
including the joint-group and multi-strata blood pressure table.

</details>

## Installation

Requires R 4.1 or later. **After CRAN publication**, install from CRAN:

```r
install.packages("tinyard")
```

For now, install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("Polkas/tinyard")
```

## Quick start

Start with `adsl`, the synthetic subject-level dataset (`?adam`). Every
table is two steps: an `ard_*()` function computes the unrounded Analysis
Results Data (ARD) as a plain data frame, and the matching `tbl_*()`
function displays it without recomputing anything.

```r
library(tinyard)

itt <- adsl[adsl$ITTFL == "Y", ]

# Compute the unrounded ARD for QC.
demographics_ard <- ard_summary(itt,
  by = "TRT01A", variables = c("AGE", "SEX", "BMIBL"),
  label = c(AGE = "Age (years)", SEX = "Sex", BMIBL = "BMI"),
  overall = TRUE, p = TRUE
)
# Statistics only; layout rows carry group order, N, and labels.
head(subset(demographics_ard,
  !startsWith(context, "design") & stat_name != "order"
))

# Format the same results as a clinical table.
demographics_table <- demographics_ard |>
  tbl_summary() |>
  add_title("Demographics")
demographics_table
```

The ARD also holds layout (design) rows, with `context` starting with
`"design"` or `stat_name == "order"`, that record group order, denominators,
and labels so a saved ARD can rebuild the table. A table's `$ard` keeps only
the displayed statistics, without these layout rows, so filter them out
before comparing it with the full ARD.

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

[Style and save the demographics table](https://polkas.github.io/tinyard/articles/clinical-tables.html#save-tables-and-ard).

Add display text with `add_title()`, `add_footnote()`, `modify_header()`,
and `modify_spanning_header()`; combine tables with `tbl_stack()`.
The ARD is a plain data frame, not a `cards` or `cardx` object.

## Analyses and their tables

| Compute | Display | Results |
|---|---|---|
| `ard_summary()` | `tbl_summary()` | Descriptive statistics, tests, non-missing counts, treatment differences |
| `ard_ae()` | `tbl_ae()` | Adverse-event incidence by SOC and PT, optional maximum grade and risk differences |
| `ard_lab_shift()` | `tbl_lab_shift()` | Baseline to post-baseline laboratory category shifts |
| `ard_ancova()` | `tbl_ancova()` | ANCOVA LS means and differences versus a reference arm |
| `ard_model()` | `tbl_model()` | Coefficients of a fitted `lm()` or logistic `glm()` |
| `ard_person_time()` | `tbl_person_time()` | Exposure-adjusted event rates with exact Poisson limits |

Where an analysis supports multiple `by` columns, `by = c("TRT01A", "SEX")`
defines joint treatment-by-sex groups. For a joint-group contrast, give
one reference level per `by` column in the same order, for example
`reference = c("Placebo", "F")`. The descriptive builders
`ard_continuous()` and `ard_categorical()` also accept one or more `strata`
columns and summarize each observed stratum tuple separately. Strata do
not define comparison groups. ANCOVA still supports visit strata through
`visit`, and the stratum in a `mantelhaen.test` specification configures
that test only.

For example, blood pressure by treatment-by-sex groups, with parameter and
visit strata, takes one `ard_continuous()` call and a row layout:

```r
saf <- adsl[adsl$SAFFL == "Y", ]
vs <- merge(advs[advs$SAFFL == "Y" & advs$AVISIT == "Week 8", ],
  saf[c("USUBJID", "SEX")], by = "USUBJID")
vs_ard <- ard_continuous(vs,
  by = c("TRT01A", "SEX"), variables = c("BASE", "AVAL", "CHG"),
  strata = c("PARAMCD", "AVISIT")
)
params <- c(SYSBP = "Systolic BP (mmHg)", DIABP = "Diastolic BP (mmHg)")
rows <- do.call(rbind, lapply(names(params), function(param) data.frame(
  variable = c("AVAL", "BASE", "AVAL", "CHG"),
  label = c(params[[param]], "Baseline", "Week 8", "Change"),
  template = c("", rep("{mean} ({sd})", 3L)),
  row_type = c("label", "level", "level", "level"),
  strata1 = "PARAMCD", strata1_level = param,
  strata2 = "AVISIT", strata2_level = "Week 8",
  digits = 1L
)))
tbl_from_ard(vs_ard, rows, by = c("TRT01A", "SEX"), stub_label = "Mean (SD)") |>
  add_title("Blood pressure at Week 8 by treatment and sex")
```

![Blood pressure at Week 8: treatment arms span female and male columns, with systolic and diastolic blocks of baseline, Week 8, and change mean (SD).](man/figures/readme-groups-strata.png)

The `tbl_*()` functions take only an ARD, never raw data. For any other
layout, combine `ard_continuous()`, `ard_categorical()`, or your own results
with `tbl_from_ard()` (see below).

## Compute once, display many times

The public ARD schema is zero or more `groupN`/`groupN_level` pairs,
then zero or more `strataN`/`strataN_level` pairs (each numbered from 1),
then `variable`, `variable_label`, `context`, `stat_name`, `stat_label`,
`stat_value`, and `fmt_fn`. Values are unrounded numbers in `stat_value`;
the other columns are character. Pooled rows have all group fields
missing; across-group tests retain group names with missing levels.
Contrast rows identify the comparison arm, not a `"treatment vs reference"`
label.

Table-level ARDs store numeric layout rows for group order, `N`, reference,
and row and variable order. Save the full ARD as RDS or with
`write_ard_csv()` to rebuild the table without input records. Legacy CSVs
with the old fixed selectors are rejected; regenerate them from the original
analysis.

```r
library(tinyard)

ard <- ard_summary(adsl[adsl$ITTFL == "Y", ],
  by = "TRT01A", variables = c("AGE", "SEX"),
  label = c(AGE = "Age (years)", SEX = "Sex"),
  overall = TRUE, p = TRUE, n = TRUE, difference = TRUE,
  reference = "Placebo"
)
path <- tempfile(fileext = ".rds")
saveRDS(ard, path)
saved <- readRDS(path)
unlink(path)

tbl_summary(saved)
tbl_summary(saved, difference_digits = 2)
tbl_summary(saved, variables = "AGE",
  statistic = "{median} ({min}, {max})", digits = 1,
  overall = FALSE, p = FALSE, n = FALSE, difference = FALSE,
  missing = "no"
)

means <- subset(saved,
  group1 %in% "TRT01A" & variable == "AGE" & stat_name == "mean"
)
barplot(means$stat_value, names.arg = means$group1_level,
  ylab = "Mean age (years)"
)

# QC: reconcile against an independent base-R calculation.
itt <- adsl[adsl$ITTFL == "Y", ]
m <- tapply(itt$AGE, itt$TRT01A, mean)
expected <- data.frame(group1 = "TRT01A", group1_level = names(m),
  variable = "AGE", context = "variable", stat_name = "mean",
  stat_value = as.vector(m))
compare_ard(means, expected)  # three empty data frames: no discrepancies
```

In `tbl_summary()`, `overall`, `p`, `n`, and `difference` default to `NULL`
(show if computed), and `FALSE` hides the column. A display cannot request
results that were not computed. `difference_digits` changes only the
display precision of contrasts, never the ARD. Aggregates can still disclose
sensitive information, especially in small groups; review them before
sharing. See the [ARD and QC guide](https://polkas.github.io/tinyard/articles/ard-qc.html) for details.

## Render your own results

The `ard_*()`/`tbl_*()` pairs cover common tables. For every other
analysis, compute the results yourself (base R or any package), store them
as a flat numeric ARD with `ard_custom()`, and display them with
`tbl_from_ard()`.

**New to custom ARD?** The [custom analyses vignette](https://polkas.github.io/tinyard/articles/custom-analyses.html#if-you-already-have-calculated-results)
walks through constructing the data frame and its display layout from
calculated results. See `?tbl_from_ard` for the required columns and keys.
The function rejects invalid ARD schemas, duplicate keys, and missing
requested results rather than silently displaying the wrong cells. It does
not verify that your statistical calculations are correct; use independent
QC for that.

This example computes ADAS-Cog responders at Week 8 (LOCF, efficacy
population) with Wilson 95% CIs:

```r

library(tinyard)

pop <- adqs[adqs$EFFFL == "Y" & adqs$PARAMCD == "ADASCOG" &
              adqs$AVISIT == "Week 8" & adqs$ANL02FL == "Y", ]
arms <- levels(pop$TRT01P)
n <- as.vector(tapply(pop$CRIT1FL == "Y", pop$TRT01P, sum))
N <- as.vector(table(pop$TRT01P))
ci <- binom_interval(n, N, method = "wilson")

# One ARD row per arm and statistic, unrounded; percentages on a 0-100 scale.
responders <- data.frame(TRT01P = factor(arms, levels = arms), n, N,
  pct = 100 * ci$estimate, ci_low = 100 * ci$conf.low, ci_high = 100 * ci$conf.high
)
ard <- ard_custom(responders, by = "TRT01P", variable = "CRIT1FL",
  variable_label = "ADAS-Cog improvement >= 4 points",
  context = "responder",
  stats = c("n", "N", "pct", "ci_low", "ci_high"),
  fmt_fn = c(n = "integer", N = "integer", pct = "percent",
    ci_low = "percent", ci_high = "percent")
)

layout <- data.frame(
  variable = "CRIT1FL",
  context = "responder",
  label = c("Responders, n/N (%)", "95% CI (Wilson)"),
  template = c("{n}/{N} ({pct}%)", "({ci_low}, {ci_high})"),
  digits = 1L
)
as_tinytable(tbl_from_ard(ard, layout, by = "TRT01P"))
```

The layout controls what is displayed, not what is calculated: the table
keeps the matched results at full precision in its `ard` for QC, and supports
the same display verbs and RTF export as other tables. A requested key that
does not exist is an error, never a silently blank cell. The
[custom analyses guide](https://polkas.github.io/tinyard/articles/custom-analyses.html) extends this example
with treatment differences and p-values in one table (using `cells` and
structural blanks), independent QC with `compare_ard()`, and common pitfalls.

## More ADaM examples

The shipped data are synthetic and share subject IDs and treatment
assignments. The [Clinical tables and ARD vignette](https://polkas.github.io/tinyard/articles/clinical-tables.html)
shows which records to select and how to export the results.

| Dataset | Worked example |
|---|---|
| ADSL | [Demographics by treatment arm](https://polkas.github.io/tinyard/articles/clinical-tables.html#demographics-from-adsl) |
| ADAE | [Treatment-emergent adverse event incidence](https://polkas.github.io/tinyard/articles/safety-tables.html#adverse-event-incidence) |
| ADLB | [Baseline-to-post-baseline laboratory shifts](https://polkas.github.io/tinyard/articles/safety-tables.html#laboratory-shifts) |
| ADVS | [Blood pressure and change from baseline](https://polkas.github.io/tinyard/articles/clinical-tables.html#vital-signs-from-advs) |
| ADQS | [Cognitive score change and ANCOVA from analysis flags](https://polkas.github.io/tinyard/articles/clinical-tables.html#cognitive-scores-from-adqs) |
| ADEX | [Treatment duration and RTF export](https://polkas.github.io/tinyard/articles/clinical-tables.html#treatment-duration-from-adex) |

## ARD and rendering

At the ARD layer, `ard_categorical()` supports one observed stratum and
explicitly keyed record-count denominators. `binom_interval()` calculates
Wilson or exact binomial intervals. Paired t-tests and Wilcoxon signed-rank
tests are available through the `test` argument of `ard_summary()` when you
provide a pair identifier.

`as_tinytable()` returns a native `tinytable`, so it works with `tinytable`
verbs such as `tinytable::save_tt()` and with `tinytable`-based packages such
as `modelsummary`. `as_rtf()` writes native RTF with no extra package. With
`flextable` installed, `flextable::as_flextable()` converts a table for
`flextable` outputs and `gridify` page layouts.

## Learn more

Start with the [clinical tables overview](https://polkas.github.io/tinyard/articles/clinical-tables.html). The
installed guides are:

- `clinical-tables`: quick start and the parts of a result.
- `object-model`: composed parts, copy-returning verbs, and renderer adapters.
- `custom-analyses`: compute any analysis yourself and display it with `tbl_from_ard()`.
- `ard-qc`: reuse a saved ARD and reconcile it against an independent calculation.
- `hypothesis-tests`: choose tests and compare p-values with base R.
- `safety-tables`: adverse-event incidence and laboratory shifts.
- `tinytable-export`: customize, style, and save with `tinytable`.
- `rtf-export`: page and column layout for native RTF.
- `gridify`: paged outputs with `flextable` and `gridify`.

After installing a package archive built with vignettes (see the
[build instructions](https://github.com/Polkas/tinyard/blob/main/CONTRIBUTING.md)), run:

```r
vignette("clinical-tables", package = "tinyard")
vignette("custom-analyses", package = "tinyard")
vignette(package = "tinyard")  # List all installed vignettes
browseVignettes("tinyard")     # Browse them as HTML
```

[Contributing](https://github.com/Polkas/tinyard/blob/main/CONTRIBUTING.md) · [Code of conduct](https://github.com/Polkas/tinyard/blob/main/CODE_OF_CONDUCT.md) ·
[S4 object model](https://github.com/Polkas/tinyard/blob/main/inst/UML/UML_graph.md)
