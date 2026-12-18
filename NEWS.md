# tinyard 0.3.4.9000

* New vignette `custom-analyses` shows the supported route for analyses
  without a dedicated builder: compute results, store them as ARD, and
  display them with `tbl_from_ard()`, using a Week 8 ADAS-Cog responder
  analysis as the worked example.
* Rebuild the synthetic ADaM data with analysis flags: `adsl` gains
  `RANDFL`, `EFFFL`, `TRTEDT`, `EOSSTT`, and `DCSREAS`; `adae` gains onset
  dates; `adqs` adds the CIBIC+ parameter, a Week 4 visit, LOCF records
  (`DTYPE`), `ANL01FL`, `ANL02FL`, `EFFFL`, and responder criteria; and the
  new `adtte` holds time to first dermatologic event. ADQS examples now
  select records with these flags.
* Add `ard_ancova()` for fixed-effects ANCOVA with base R `lm()`: numeric
  ARD with LS means, differences versus a reference arm, an overall F test,
  one independent fit per visit with `visit`, and equal or proportional
  weighting of categorical covariate levels. Display the results with
  `tbl_from_ard()`.
* Add `tbl_from_ard()` to render custom layouts from precomputed numeric ARD.
  Its optional `cells` map supports mixed arm, contrast, global-test, and
  structurally blank cells while keeping missing requested results as errors.
* `ard_model()` now stores coefficient p-values with
  `fmt_fn = "pvalue"` instead of `"decimal"`, so they display as `<0.001` and
  `>0.999` at the bounds. Values are unchanged.
* Add the base-R Brunner-Munzel test (`"brunner.munzel"`) to `add_p()` for
  two-arm stochastic superiority comparisons without equal-shape assumptions,
  and document that `"fisher.test"` gives the Fisher-Freeman-Halton test for
  tables larger than 2 x 2. 
  Document the independent-observation assumption for the Brunner-Munzel test.
* Render tables in knitr documents, including pkgdown articles, as embedded
  HTML rather than printed markup text.
* Clarify that hypothesis tests are opt-in and follow the protocol,
  statistical analysis plan, and sponsor standards.

# tinyard 0.3.4

* Ensure Wilson confidence intervals return exact 0 and 1 bounds when all
  observations are failures or successes.
* Make the tied-value Wilcoxon test case follow the behavior of the installed
  R version.
* Use generic sans font defaults in the gridify vignette for portable PDF
  output.

# tinyard 0.3.3

First public release of the `tinyard` package.
