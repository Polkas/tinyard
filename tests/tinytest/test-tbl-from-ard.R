library(tinyard)

# Labels deliberately cannot identify a result; the complete key must.
results <- data.frame(
  group_var = "arm",
  group_level = rep(c("A", "B"), 5L),
  strata_var = "visit",
  strata_level = rep(c("Baseline", "Baseline", "Week 8", "Baseline", "Baseline"),
    each = 2L
  ),
  variable = "response",
  variable_label = "Response",
  context = rep(c("Yes", "Yes", "Yes", "No", "Yes"), each = 2L),
  stat_name = rep(c("n", "p", "n", "n", "N"), each = 2L),
  stat_label = "Result",
  stat_value = c(2, 0, 100 / 3, NA_real_, 5, 7, 4, 0, 6, 0),
  fmt_fn = rep(c("integer", "percent", "integer", "integer", "integer"), each = 2L)
)
shuffled <- results[c(3L, 10L, 6L, 2L, 7L, 4L, 8L, 1L, 9L, 5L), ]
extra_group <- transform(results[9L, ], group_level = "C", stat_value = 11)
ard <- rbind(
  transform(results[1L, ], group_var = "cohort", group_level = "Z"),
  extra_group,
  shuffled,
  transform(results[c(1L, 3L), ], group_level = "C", stat_value = c(9, 900 / 11)),
  transform(results[1L, ], group_var = "cohort", stat_value = 99),
  transform(results[1L, ], strata_var = "site", stat_value = 40),
  transform(results[1L, ], variable = "eligibility", stat_value = 20)
)
rows <- data.frame(
  variable = c("section", rep("response", 3L)),
  label = c("Response by visit", "Baseline yes", "Week 8 yes", "Baseline no"),
  template = c("", "{n} ({p}%)", "{n}", "{n}"),
  context = c("variable", "Yes", "Yes", "No"),
  strata_var = "visit",
  strata_level = c("Baseline", "Baseline", "Week 8", "Baseline"),
  digits = c(0L, 2L, 3L, 1L),
  row_type = c("label", rep("level", 3L))
)
labels <- c(B = "Active", A = "Control")
tab <- tbl_from_ard(ard, rows, by = "arm", column_labels = labels,
  stub_label = "Outcome"
)

expect_true(methods::is(tab, "tinyard"))
expect_true(methods::validObject(tab))
expect_identical(tab@state$kind, "custom")
expect_identical(unname(tab$meta$headers), c("Outcome", "Active", "Control"))
ids <- names(tab$meta$headers)[-1L]
expect_identical(tab$table_body$label, rows$label)
expect_identical(tab$table_body$row_type, rows$row_type)
expect_identical(tab$table_body[[ids[1L]]], c("", "0 (-%)", "7", "0"))
expect_identical(tab$table_body[[ids[2L]]], c("", "2 (33.33%)", "5", "4"))
# Selection drops unrelated results, but neither reorders nor rounds the ARD.
expect_identical(as.list(tab$ard), as.list(subset(shuffled, stat_name != "N")))

# C appears first in the requested group_var, on a statistic not displayed.
defaults <- tbl_from_ard(ard, rows[2L, !names(rows) %in% c("digits", "row_type")],
  by = "arm"
)
expect_identical(unname(defaults$meta$headers), c("Characteristic", "C", "A", "B"))
expect_identical(defaults$table_body$row_type, "level")
expect_identical(unname(unlist(defaults$table_body[names(defaults$meta$headers)[-1L]])),
  c("9 (81.8%)", "2 (33.3%)", "0 (-%)")
)

# Having a p row for A or C does not satisfy a missing p row for B.
absent <- subset(ard, !(group_var == "arm" & group_level == "B" & stat_name == "p"))
msg <- tryCatch({
  tbl_from_ard(absent, rows, by = "arm", column_labels = labels)
  ""
}, error = conditionMessage)
expect_true(grepl("\\bp\\b", msg))
expect_true(grepl("Baseline yes|row[^[:alnum:]]*2\\b", msg, ignore.case = TRUE))
expect_true(grepl("Active|\\bB\\b|col(umn)?[^[:alnum:]]*1\\b", msg, ignore.case = TRUE))

# Even an unused duplicate is invalid; changing its value does not change its key.
duplicate <- rbind(ard, transform(extra_group, stat_value = 12))
expect_error(tbl_from_ard(duplicate, rows, by = "arm", column_labels = labels),
  "[Dd]uplicate|unique"
)
expect_error(tbl_from_ard(ard[rev(names(ard))], rows, by = "arm", column_labels = labels),
  "columns|schema"
)
literal <- rows
literal$template[1L] <- "not a placeholder"
expect_error(tbl_from_ard(ard, literal, by = "arm", column_labels = labels))

# Metadata verbs and both renderers work without access to analysis data.
decorated <- tab |>
  modify_header(label = "Endpoint") |>
  add_title("Custom results") |>
  add_footnote("Source: precomputed results.")
expect_identical(decorated$ard, tab$ard)
tt <- as_tinytable(decorated)
expect_true(methods::is(tt, "tinytable"))
html <- paste(tinytable::save_tt(tt, "html"), collapse = "\n")
rtf <- as_rtf(decorated)
for (text in c(html, rtf)) {
  expect_true(all(vapply(
    c("Endpoint", "Active", "Custom results", "2 (33.33%)", "Source: precomputed results."),
    grepl, logical(1), x = text, fixed = TRUE
  )))
}
expect_error(add_p(tab))
expect_error(add_n(tab))
expect_error(add_overall(tab))
expect_error(add_difference(tab))

# by = NULL accepts both canonical ungrouped encodings, in separate sources.
overall_ard <- ard_continuous(data.frame(score = c(1, 1, 2)), variables = "score")
overall <- tbl_from_ard(overall_ard,
  data.frame(variable = "score", label = "Mean", template = "{mean}")
)
expect_identical(length(overall$meta$headers), 2L)
expect_identical(overall$table_body[[names(overall$meta$headers)[2L]]], "1.3")
expect_identical(as.list(overall$ard), as.list(subset(overall_ard, stat_name == "mean")))

fit <- stats::lm(score ~ dose, data = data.frame(dose = 0:3, score = c(1, 2, 4, 5)))
model_ard <- ard_model(fit)
model <- tbl_from_ard(model_ard, data.frame(
  variable = "dose", label = "Dose coefficient", template = "{estimate} ({std.error})",
  context = "model:coefficient:response:student-t", digits = 2L
))
expect_identical(length(model$meta$headers), 2L)
expect_identical(model$table_body[[names(model$meta$headers)[2L]]], "1.40 (0.14)")
expect_identical(as.list(model$ard), as.list(subset(model_ard,
  variable == "dose" & stat_name %in% c("estimate", "std.error")
)))

# Test results can be grouped by the comparison variable but have no arm level.
test_ard <- transform(subset(model_ard, variable == "dose" & stat_name == "p.value"),
  group_var = "arm", stat_value = 0.00005, fmt_fn = "pvalue"
)
p_rows <- data.frame(
  variable = "dose", label = "Treatment comparison", template = "{p.value}",
  context = test_ard$context, digits = c(NA, 5)
)
p_table <- tbl_from_ard(test_ard, p_rows, by = "arm",
  column_labels = stats::setNames("p-value", NA_character_)
)
expect_identical(p_table$table_body[[names(p_table$meta$headers)[2L]]],
  c("<0.001", "0.00005")
)
expect_identical(p_table$ard, test_ard)
