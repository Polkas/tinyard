---
name: tinyard
description: Help users build, export, and quality-check clinical trial tables and listings with the tinyard R package. Use when working with tinyard analysis results, ADaM summaries, adverse events, custom analyses, listings, table formatting, or RTF export.
license: GPL-3
---

# tinyard

Use tinyard to compute flat, numeric Analysis Results Data (ARD), display
those results as clinical tables, and inspect the unrounded values. Raw
listings are a separate display-only workflow.

Check the installed package version and its help before using an API:
`packageVersion("tinyard")`, `help("ard_summary", package = "tinyard")`,
and `vignette(package = "tinyard")`. Features described here may not exist
in older installed releases.

## Core workflow

1. Select the intended analysis population and records explicitly.
2. Compute results with an appropriate `ard_*()` producer.
3. Use its matching `tbl_*()` builder; builders display stored results and
   do not calculate missing statistics.
4. Decorate the table and export it. Keep the ARD for independent QC.

```r
library(tinyard)

d <- data.frame(
  arm = c("A", "A", "B", "B"),
  age = c(45, 50, 60, NA),
  sex = factor(c("F", "M", "F", "F"))
)
results <- ard_summary(d, by = "arm", variables = c("age", "sex"),
  overall = TRUE)
tab <- tbl_summary(results) |>
  add_title("Demographics")

tab$table_body
tab$ard
trace_ard(tab)
as_tinytable(tab)
```

`results` includes design rows; `tab$ard` contains the results used by the
display. `trace_ard()` maps displayed cells to their unrounded ARD rows.
For independent QC, compare like-for-like keys and statistics with
`compare_ard(actual, expected)`; check `$ok`, `$missing`, `$extra`, and
`$changed`. A partial independent calculation should be compared with the
corresponding subset, not an entire producer ARD with design rows.

## Choose the producer and table builder

| Analysis | Compute | Display |
|---|---|---|
| Descriptive summaries and tests | `ard_summary()` | `tbl_summary()` |
| Subject disposition | `ard_disposition()` | `tbl_disposition()` |
| Adverse event incidence | `ard_ae()` | `tbl_ae()` |
| Laboratory shifts | `ard_lab_shift()` | `tbl_lab_shift()` |
| ANCOVA | `ard_ancova()` | `tbl_ancova()` |
| Model coefficients | `ard_model()` | `tbl_model()` |
| Exposure-adjusted rates | `ard_person_time()` | `tbl_person_time()` |
| Precomputed or other results | `ard_custom()` | `tbl_from_ard()` |

Use `ard_continuous()` and `ard_categorical()` for lower-level descriptive
ARD. Use `tbl_from_ard()` for a custom layout, specifying result variables,
contexts and statistic placeholders. It selects existing keys; it does not
recompute results. A missing requested key is an error, not a zero.

Compute tests, differences, and an overall column in `ard_summary()` when
needed, for example `p = TRUE`, `difference = TRUE`, or `overall = TRUE`.
The table builder can only display results present in its input ARD.

## Groups, strata, and denominators

`by` defines display groups; multiple columns form joint groups. `strata`
defines independently analysed subsets. Follow each producer's population
and missing-data rules rather than assuming a denominator.

`ard_total_n()`, `ard_missing()`, and `ard_tabulate_value()` count
**records**, not distinct subjects. Select or deduplicate records upstream
when the analysis requires a subject denominator.

- `ard_total_n()` counts eligible records.
- `ard_missing()` reports `n_miss`, `p_miss`, `n_nonmiss`, `p_nonmiss`,
  and `N_obs`; `N_obs` includes missing and non-missing records.
- `ard_tabulate_value()` counts the explicitly selected `value`. Its default
  denominator is the non-missing responses; an external denominator may be
  supplied. `missing = TRUE` adds variable-level missingness.

```r
library(tinyard)

d <- data.frame(arm = c("A", "A", "B"), flag = c("Y", NA, "N"))
totals <- ard_total_n(d, by = "arm")
missing <- ard_missing(d, by = "arm", variables = "flag")
positive <- ard_tabulate_value(d, by = "arm", variables = "flag",
  value = "Y")
combined <- ard_stack(list(totals, missing, positive))
```

`ard_stack()` combines a list of compatible, already computed ARDs; it
does not pool data or recalculate statistics. `bind_ard()` accepts
individual ARDs as separate arguments. `ard_strata()` reruns a
single-data-frame analysis in each stratum; for producers needing a
separate `population`, use the producer's native `strata` argument.

## Adverse events

Supply the intended event records and a separate subject-level safety
population. `ard_ae()` uses distinct subjects and population denominators;
it does not decide which events are treatment-emergent.

```r
library(tinyard)

population <- data.frame(id = 1:4, arm = c("A", "A", "B", "B"))
events <- data.frame(id = c(1L, 1L, 3L), soc = "Skin",
  pt = c("Rash", "Rash", "Itch"))
ae <- ard_ae(events, population = population, by = "arm", subject = "id",
  soc = "soc", pt = "pt", sort = "frequency")
ae_table <- tbl_ae(ae, min_pct = 25)
```

`min_pct = 25` means 25%, not 0.25%. It filters preferred terms using
unrounded incidence in any treatment group with a positive denominator.
Filtering in `tbl_ae()` leaves the input ARD unchanged; filtering in
`ard_ae()` removes terms from the produced ARD. Older stratified AE ARDs
with different group sets across strata may need to be regenerated from
the original population and records.

## Listings and export

`tbl_listing()` displays raw records without creating analysis results.
Grouping keys move left and consecutive repeats are suppressed.
`sort = FALSE` preserves input row order; `na_str = ""` displays missing
raw values as blanks. `digits` can set fixed decimal places for selected
numeric columns using base R formatting.

```r
library(tinyard)

records <- data.frame(subject = c("01", "01", "02"),
  visit = c("Baseline", "Week 4", "Baseline"), result = c(12, 14.5, NA))
listing <- tbl_listing(records, group_by = "subject",
  digits = c(result = 1), na_str = "Missing") |>
  add_title("Subject listing")

rtf <- as_rtf(listing, repeat_keys = TRUE)
```

RTF readers decide page breaks. By default suppressed listing keys do not
automatically reappear on continuation pages. `repeat_keys = TRUE` prints
keys on every RTF row; inspect the paginated document. Use `col_widths`
in `as_rtf()` to override automatic widths.

Use `as_rtf(tab, file = "table.rtf")` for native RTF,
`tinytable::save_tt(as_tinytable(tab), ...)` for tinytable formats, or
`flextable::as_flextable(tab)` when flextable is installed. Table and
listing objects support `modify_header()`, `add_title()`, and
`add_footnote()`.

## Percentages, rounding, and missing values

- ARD percentages use percentage units: store `25` for 25%, not `0.25`.
  Some percentage-valued statistics, such as a coefficient of variation,
  can exceed 100. P-values remain on the 0-to-1 scale.
- Display rounding does not change stored ARD. When `tinyard.round_type`
  is unset, summary tables retain their legacy display calculation and
  listings with `digits` retain base R formatting. Set it to `"round5"`
  for explicit decimal ties away from zero or to `"even"` for base R
  `round()`. `round5()` can also be called directly.
- `options(tinyard.missing = "NE")` controls non-estimable table results;
  listing raw missing values use `na_str` instead.

Restore global options after temporarily changing them:

```r
library(tinyard)

local({
  old <- options(tinyard.round_type = "round5")
  on.exit(options(old), add = TRUE)
  stopifnot(round5(2.25, 1) == 2.3)
})
```
