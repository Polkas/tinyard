# tinyard 0.5.3.9000

* `round5()` rounds decimal ties away from zero. The new `tinyard.round_type`
  option controls display rounding without changing the default or stored ARD.
* Add `ard_total_n()`, `ard_missing()`, and `ard_tabulate_value()` for
  population counts, missingness (`n_miss`, `p_miss`, `n_nonmiss`,
  `p_nonmiss`, `N_obs`), and selected-value counts and percentages.
  Selected-value summaries accept externally supplied denominators.
  `ard_categorical(missing = TRUE)` adds variable-level missingness.
* Add `ard_stack()` to combine a list of computed ARDs and `ard_strata()` to
  rerun an analysis within strata, optionally adding pooled results.
* `ard_ae()` and `tbl_ae()` accept `min_pct` to filter preferred terms by
  unrounded incidence in any treatment arm. `tbl_ae()` leaves its input
  ARD unchanged.
* Stratified `ard_ae()` retains the full population's treatment groups in
  every stratum, including character-coded groups with no subjects there.
* `tbl_listing()` formats raw-data listings and has an empty `$ard`. Apply the
  existing decoration verbs and export to RTF, tinytable, or flextable.
  `group_by` key columns move to the left and suppress
  repeated values; `sort = TRUE` sorts by them, headers default to column
  `label` attributes, and `na_str` sets the missing-value text.
  `digits` formats selected numeric columns and respects an explicitly
  selected rounding option. RTF listings use content-based default column
  widths; `repeat_keys = TRUE` shows keys on every row.
* New option `tinyard.missing` sets the text displayed for missing (not estimable) results in every table builder and output format; the default remains `"NE"`.
* The clinical table gallery adds examples with unused factor levels, missing values, an empty treatment group, and a laboratory shift table with no eligible records.
* Stratified tables such as `tbl_ae()` no longer fail when the ARD is subset to some strata, for example to show one country; the table gallery has an example.
* The custom analyses vignette shows how to write your own `ard_*()`/`tbl_*()` pair with `ard_custom()` and `tbl_from_ard()`, using a responder analysis by arm.
* New vignette, "Plots from numeric ARD", shows how to draw base R plots from
  the same unrounded results used in a table.

# tinyard 0.5.3

* Add `ard_disposition()` and `tbl_disposition()` for subject status,
  population flags and reasons, with explicit denominators and missing values.
* Correct factor and logical main-effect labels in logistic model tables
  when the fitted model retains the information needed to identify them.
* Update the documentation, including a README workflow diagram, a clinical
  table gallery, and guidance for displaying custom results.

# tinyard 0.5.1

* Display fixes from user acceptance testing: RTF keeps stratum and
  variable heading rows with the following rows; LaTeX/PDF footnotes no
  longer break compilation; DOCX keeps every footnote and the caption;
  indented labels (strata, levels) render as real indents in HTML, LaTeX
  and Typst.
* `add_footnote()` rejects the reserved `[k] ` prefix on every line, not
  just the first. `tbl_stack()` names the columns whose headers differ.
* `tbl_summary()` errors clearly when a `by` level is literally "Overall" and the pooled column is shown.
* ARDs now use numbered `groupN`/`groupN_level` and
  `strataN`/`strataN_level` pairs instead of the former single selectors.
  Regenerate saved ARDs and rebuild serialized tables from their analyses;
  legacy CSVs are rejected. Categorical denominator inputs must use the
  analysis's selectors, plus `variable` and `N`.
* Multiple `by` columns define joint comparison groups, with one reference
  level per column for contrasts. Group-order and reference details are
  stored in design rows; `design:by` rows are no longer exported.
* `ard_summary()`, `ard_continuous()`, and `ard_categorical()` accept
  multiple `strata` columns. `ard_summary()` computes tests and differences
  within each stratum, and `tbl_summary()` shows a stratified ARD as blocks
  under nested headings, with header `N` only when it is equal across
  strata.
* `ard_ae()`, `ard_lab_shift()`, and `ard_person_time()` accept `strata`:
  each subject's stratum comes from `population`, and each stratum is
  analysed as its own population. `tbl_ae()`, `tbl_lab_shift()`,
  `tbl_person_time()`, and `tbl_ancova()` show stratified ARDs as one block
  per stratum under `column: level` headings, like `tbl_summary()`.
  Stratified ARDs store one `design:strata` row per stratum tuple to fix
  the display order. `ard_model()` takes a fitted model and has no strata.
* `strata` follows `by` in every producer that has it. In
  `ard_summary()`, `ard_continuous()`, and `ard_categorical()`, `variables`
  is now the fourth argument; in `ard_ae()`, `ard_lab_shift()`, and
  `ard_person_time()`, `subject` is now the fifth. Name arguments after
  `by` in positional calls.
* `ard_ancova(visit = )` is replaced by `strata`, which accepts
  several columns and treats missing values as their own stratum.
* A table's `meta$Ns` may be empty when its columns have no single
  population count.
* Add `ard_custom()` for precomputed results. In `tbl_from_ard()`, `by`
  selects stored grouping columns; row and cell selectors specify strata.
* Native Word export requires tinytable 0.20.0 or later. Standalone DOCX
  files preserve table styling without Pandoc.
* `tbl_stack()` keeps the cell maps of its inputs when one input has none,
  so `trace_ard()` still traces the other inputs' cells.

# tinyard 0.4.1

* Standardize the API: `ard_*()` computes results and `tbl_*()` displays the
  corresponding ARD. Add `ard_summary()` and `tbl_ancova()`, `tbl_model()`,
  and `tbl_person_time()`; add treatment differences to `ard_ae()`.
* Store table layout and group metadata in ARDs so saved results can rebuild
  tables. `ard_person_time()` now stores its confidence level.
* Remove `analyze_*()`, `tbl_from_analysis()`, the analysis-object print
  method, and the data verbs `add_p()`, `add_overall()`, `add_n()`, and
  `add_difference()`. Summary and safety table functions now accept ARDs.
* Extend `tbl_from_ard()` with explicit cell maps for custom layouts; add the
  `custom-analyses` vignette. Add the base-R Brunner-Munzel test and clarify
  test selection and assumptions.
* Add ANCOVA results and tables, improve model p-value formatting, and
  expand synthetic ADaM examples and analysis flags.
* Render tables as embedded HTML in knitr documents.

# tinyard 0.3.4

* Ensure Wilson confidence intervals return exact 0 and 1 bounds when all
  observations are failures or successes.
* Make the tied-value Wilcoxon test case follow the behavior of the installed
  R version.
* Use generic sans font defaults in the gridify vignette for portable PDF
  output.

# tinyard 0.3.3

First public release of the `tinyard` package.
