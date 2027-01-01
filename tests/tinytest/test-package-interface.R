expect_true("package:tinyard" %in% search())
expect_true(methods::isClass("tinyard"))
expect_true(all(c(
  "ard_continuous", "ard_categorical", "ard_ae", "ard_lab_shift",
  "ard_summary", "tbl_summary", "tbl_ae", "tbl_lab_shift",
  "modify_header", "add_footnote", "tbl_stack",
  "as_tinytable", "as_rtf", "compare_ard", "ard_model"
) %in% getNamespaceExports("tinyard")))
expect_identical(
  names(formals(ard_lab_shift)),
  c(
    "data", "population", "by", "strata", "subject", "parameter",
    "baseline", "post_baseline", "breaks", "categories",
    "post_rule"
  )
)
expect_identical(
  names(formals(ard_ae)),
  c(
    "data", "population", "by", "strata", "subject", "soc", "pt", "sort",
    "grade",
    "difference", "reference", "conf.level", "method", "min_pct"
  )
)
expect_identical(names(formals(tbl_ae)),
  c("ard", "difference", "difference_digits", "min_pct"))
expect_identical(names(formals(tbl_lab_shift)), "ard")
expect_false(any(c("analyze_ae", "analyze_lab_shift", "analyze_summary",
  "tbl_from_analysis", "add_overall", "add_p", "add_n", "add_difference") %in%
  getNamespaceExports("tinyard")))
expect_identical(
  names(formals(ard_summary)),
  c(
    "data", "by", "strata", "variables", "label", "type", "overall", "p",
    "test", "n", "difference", "reference", "conf.level", "method"
  )
)
expect_identical(
  names(formals(tbl_summary)),
  c(
    "ard", "variables", "label", "statistic", "digits", "missing",
    "overall", "overall_last", "p", "pvalue_fun", "n", "difference",
    "difference_digits"
  )
)
expect_identical(
  names(formals(as_rtf)),
  c(
    "x", "file", "orientation", "font_size", "col_widths",
    "decimal", "footnotes", "repeat_keys"
  )
)

# Producers share one argument order: data, population (when needed), by,
# then strata.
expect_identical(names(formals(ard_person_time))[1:4],
  c("data", "population", "by", "strata"))
expect_identical(names(formals(ard_ancova))[1:4],
  c("data", "by", "strata", "response"))
for (f in list(ard_summary, ard_continuous, ard_categorical)) {
  expect_identical(names(formals(f))[1:4],
    c("data", "by", "strata", "variables"))
}
expect_null(formals(ard_lab_shift)$categories)
