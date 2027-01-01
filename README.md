# tinyard <a href='https://github.com/Polkas/tinyard'><img src='man/figures/tinyard-logo.svg' alt="tinyard on GitHub" align="right" width="200px" /></a>
[![R build status](https://github.com/Polkas/tinyard/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/Polkas/tinyard/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/Polkas/tinyard/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Polkas/tinyard)
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)

<p><strong>Clinical trial tables, backed by auditable results.</strong></p>

Build submission-style tables from ADaM-style data. Compute unrounded
Analysis Results Data (ARD) once, check or save it, then format it for
display. Additionally, build listings for raw records.

- **Built for clinical reporting:** treatment-arm denominators, missing
  counts, Overall columns, strata, and adverse event incidence thresholds.
- **Built for QC:** trace displayed statistics with `trace_ard()` and
  compare unrounded results from independent code with `compare_ard()`.
- **Lightweight:** base R statistics, native RTF without an extra package,
  and HTML, LaTeX, Word, PNG and Typst workflows through `tinytable`.

## Installation

Requires R 4.1 or later. Install the development version from GitHub:

```r
# install.packages("remotes")
remotes::install_github("Polkas/tinyard")
```

After CRAN publication:

```r
install.packages("tinyard")
```

## Two steps: compute, then display

Start with `adsl`, the included synthetic subject-level dataset.

```r
library(tinyard)

itt <- subset(adsl, ITTFL == "Y")

ard <- ard_summary(itt, by = "TRT01A", variables = c("AGE", "SEX", "BMIBL"),
  label = c(AGE = "Age (years)", SEX = "Sex", BMIBL = "BMI"),
  overall = TRUE, p = TRUE)

tbl <- tbl_summary(ard) |>
  add_title("Demographics") |>
  modify_header(label = "Characteristic")
tbl
```

To save the table, run this in your output directory. RTF export replaces
an existing file of the same name.

```r
tinytable::save_tt(as_tinytable(tbl), "demographics.html")
as_rtf(tbl, "demographics.rtf")
```

![Styled demographics table with overall and treatment-arm summaries for age, sex, and BMI, plus p-values.](man/figures/readme-demographics.png)

See [readme-figures.R](https://github.com/Polkas/tinyard/blob/main/data-raw/readme-figures.R)
for the table examples, styling, and instructions to regenerate the images.

<details>
<summary>See the animated table gallery</summary>

![Four styled tables: demographics, blood pressure by treatment and sex, treatment-emergent adverse events, and ALT shifts.](man/figures/readme-gallery.gif)

</details>

## What else you can do

The examples below use the included synthetic datasets or small inline data.

**Groups and strata.** Joint treatment-by-sex columns, with parameter and
visit blocks, in one call.

```r
saf <- subset(adsl, SAFFL == "Y")
bp <- subset(advs, SAFFL == "Y" & PARAMCD %in% c("SYSBP", "DIABP"))
vs <- merge(bp, saf[c("USUBJID", "SEX")], by = "USUBJID")
vs$SEX <- factor(vs$SEX, c("F", "M"), c("Female", "Male"))

ard_summary(vs, by = c("TRT01A", "SEX"), strata = c("PARAM", "AVISIT"),
  variables = "AVAL", label = c(AVAL = "Mean (SD)")) |>
  tbl_summary()
```

**Adverse events,** sorted by frequency, retaining preferred terms with
at least 25% incidence in any treatment arm. ARD percentages and incidence
thresholds use the 0–100 scale: `25` means 25%, not `0.25`.

```r
saf <- subset(adsl, SAFFL == "Y")
teae <- subset(adae, TRTEMFL == "Y")

ard_ae(teae, population = saf, by = "TRT01A", subject = "USUBJID",
  soc = "AEBODSYS", pt = "AEDECOD", sort = "frequency") |>
  tbl_ae(min_pct = 25)
```

**Listings** of raw records, with repeated keys suppressed and the same
titles, footnotes and exports as tables. Rows stay in input order unless
you set `sort = TRUE`. For multipage RTF, `repeat_keys = TRUE` prints keys
on every row so continuation pages retain subject context. Check the
paginated output in the intended RTF reader.

```r
events <- subset(adae, TRTEMFL == "Y", select = c(USUBJID, AEDECOD, ASTDT))
tbl_listing(events, group_by = "USUBJID", sort = TRUE) |>
  add_title("Listing 16.2.7: Adverse events") |>
  as_rtf("ae-listing.rtf", repeat_keys = TRUE)
```

**Your own analyses.** Store results from any R code with `ard_custom()`
and lay them out with `tbl_from_ard()`:

```r
estimates <- data.frame(arm = c("Placebo", "Active"),
  estimate = c(-1.237, -3.568))
custom <- ard_custom(estimates, by = "arm", variable = "CHG",
  stats = "estimate")
layout <- data.frame(variable = "CHG", context = "custom",
  label = "Estimated change", template = "{estimate}")
tbl_from_ard(custom, layout, by = "arm")
```

**Combine results.** Stack a list of compatible ARDs without recomputing
their statistics:

```r
saf <- subset(adsl, SAFFL == "Y")
ard_stack(list(
  ard_continuous(saf, by = "TRT01A", variables = "AGE"),
  ard_total_n(saf, by = "TRT01A")
))
```

**Plots.** Use the same unrounded ARD for tables and base R graphics; see
[Plots from numeric ARD](https://polkas.github.io/tinyard/articles/plotting-ard.html).

**QC.** Independently check the unrounded mean age in each arm from the
demographics example:

```r
means <- tapply(itt$AGE, itt$TRT01A, mean, na.rm = TRUE)
qc_ard <- data.frame(group1 = "TRT01A", group1_level = names(means),
  variable = "AGE", context = "variable", stat_name = "mean",
  stat_value = as.numeric(means))
age_means <- subset(ard, group1 %in% "TRT01A" & variable == "AGE" &
  stat_name == "mean")
compare_ard(age_means, qc_ard)$ok  # TRUE
```

## Functions

| Analysis | Table |
|---|---|
| `ard_summary()` descriptive statistics and tests | `tbl_summary()` |
| `ard_disposition()` subject disposition | `tbl_disposition()` |
| `ard_ae()` AE incidence by SOC/PT | `tbl_ae()` |
| `ard_lab_shift()` lab shifts | `tbl_lab_shift()` |
| `ard_ancova()` ANCOVA LS means | `tbl_ancova()` |
| `ard_model()` `lm()` / `glm()` coefficients | `tbl_model()` |
| `ard_person_time()` exposure-adjusted rates | `tbl_person_time()` |
| `ard_custom()` results computed elsewhere | `tbl_from_ard()` |

- **Building blocks:** `ard_continuous()`, `ard_categorical()`,
  `ard_total_n()`, `ard_missing()`, `ard_tabulate_value()`,
  `ard_stack()`, `ard_strata()`, `bind_ard()`, `binom_interval()`.
- **QC and I/O:** `compare_ard()`, `trace_ard()`, `write_ard_csv()`,
  `read_ard_csv()`.
- **Listings:** `tbl_listing()`.
- **Layout:** `add_title()`, `add_footnote()`, `modify_header()`,
  `modify_spanning_header()`, `tbl_stack()`.
- **Output:** `as_tinytable()`, `as_rtf()`, `flextable::as_flextable()`.

| Option | Default | Effect |
|---|---|---|
| `tinyard.round_type` | unset | `"round5"` for SAS-style rounding (`round5(2.25, 1)` is 2.3), `"even"` for base `round()` |
| `tinyard.missing` | `"NE"` | Text for results that cannot be estimated; listings use `na_str` instead |

## Learn more

- [Clinical tables](https://polkas.github.io/tinyard/articles/clinical-tables.html): ADSL, ADVS, ADQS and ADEX, counts and rounding
- [Safety tables](https://polkas.github.io/tinyard/articles/safety-tables.html): adverse events and lab shifts
- [Custom analyses](https://polkas.github.io/tinyard/articles/custom-analyses.html): your own results, `ard_stack()` and `ard_strata()`
- [Plots from numeric ARD](https://polkas.github.io/tinyard/articles/plotting-ard.html): reuse results in tables and plots
- [ARD quality control](https://polkas.github.io/tinyard/articles/ard-qc.html): compare results and trace displayed cells
- [RTF export](https://polkas.github.io/tinyard/articles/rtf-export.html): RTF and listings
- [Table gallery](https://polkas.github.io/tinyard/articles/table-gallery.html) and the [reference](https://polkas.github.io/tinyard/reference/)

Vincent Arel-Bundock, author of `tinytable`, has described `tinyard` as an
important project for the `tinytable` ecosystem (personal encouragement). The flat ARD schema shares concepts with CDISC ARS but does
not claim conformance.

[Contributing](https://github.com/Polkas/tinyard/blob/main/CONTRIBUTING.md) · [Code of conduct](https://github.com/Polkas/tinyard/blob/main/CODE_OF_CONDUCT.md) ·
[S4 object model](https://github.com/Polkas/tinyard/blob/main/inst/UML/UML_graph.md)
