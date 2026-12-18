# tinyard 0.3.4.9000

* Add `tbl_from_ard()` to render custom layouts from precomputed numeric ARD.
  Its optional `cells` map supports mixed arm, contrast, global-test, and
  structurally blank cells while keeping missing requested results as errors.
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
