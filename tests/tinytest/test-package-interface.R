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
    "data", "population", "by", "subject", "parameter",
    "baseline", "post_baseline", "breaks", "categories",
    "post_rule"
  )
)
expect_identical(
  names(formals(ard_ae)),
  c(
    "data", "by", "subject", "soc", "pt", "population", "sort", "grade",
    "difference", "reference", "conf.level", "method"
  )
)
expect_identical(names(formals(tbl_ae)),
  c("ard", "difference", "difference_digits"))
expect_identical(names(formals(tbl_lab_shift)), "ard")
expect_false(any(c("analyze_ae", "analyze_lab_shift", "analyze_summary",
  "tbl_from_analysis", "add_overall", "add_p", "add_n", "add_difference") %in%
  getNamespaceExports("tinyard")))
expect_identical(
  names(formals(ard_summary)),
  c(
    "data", "by", "include", "label", "type", "overall", "p", "test", "n",
    "difference", "reference", "conf.level", "method"
  )
)
expect_identical(
  names(formals(tbl_summary)),
  c(
    "ard", "include", "label", "statistic", "digits", "missing",
    "overall", "overall_last", "p", "pvalue_fun", "n", "difference",
    "difference_digits"
  )
)
expect_identical(
  names(formals(as_rtf)),
  c(
    "x", "file", "orientation", "font_size", "col_widths",
    "decimal"
  )
)
