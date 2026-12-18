# tinyard 0.3.4.9000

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
