expect_true("package:tinyard" %in% search())
expect_true(methods::isClass("tinyard"))
expect_true(all(c(
  "ard_continuous", "ard_categorical", "ard_ae", "ard_lab_shift",
  "tbl_summary", "tbl_ae", "tbl_lab_shift", "add_overall", "add_p", "add_n",
  "modify_header", "add_footnote", "tbl_stack", "add_difference",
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
  names(formals(tbl_summary)),
  c(
    "data", "by", "include", "label", "statistic", "digits",
    "missing", "type"
  )
)
expect_identical(
  names(formals(as_rtf)),
  c(
    "x", "file", "orientation", "font_size", "col_widths",
    "decimal"
  )
)
