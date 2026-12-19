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
expect_identical(tab$table_body[[ids[1L]]], c("", "0 (NE%)", "7", "0"))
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
  c("9 (81.8%)", "2 (33.3%)", "0 (NE%)")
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
rtf <- as_rtf(decorated, decimal = FALSE)
for (text in c(html, rtf)) {
  expect_true(all(vapply(
    c("Endpoint", "Active", "Custom results", "2 (33.33%)", "Source: precomputed results."),
    grepl, logical(1), x = text, fixed = TRUE
  )))
}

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
# The table ARD keeps source order and drops source row names.
expect_identical(p_table$ard, `rownames<-`(test_ard, NULL))

# Explicit display cells combine arm estimates, a contrast, and a global test
# without changing the full result keys or numeric precision in the ARD.
combined_ard <- data.frame(
  group_var = rep("TRT01A", 7L),
  group_level = c("Active vs Placebo", "Placebo", "Active", NA,
    "Active vs Placebo", "Active", "Active vs Placebo"),
  strata_var = rep("AVISIT", 7L),
  strata_level = rep("Week 8", 7L),
  variable = rep("CHG", 7L),
  variable_label = rep("Change", 7L),
  context = c("contrast", "arm", "arm", "global", "contrast", "arm", "contrast"),
  stat_name = c("ci_high", "mean", "max", "p.value", "estimate", "mean", "ci_low"),
  stat_label = c("Upper limit", "Mean", "Maximum", "P-value", "Estimate", "Mean", "Lower limit"),
  stat_value = c(-0.123456, NA_real_, 99, 0.012345, -1.234567, 0, -2.222222),
  fmt_fn = c("decimal", "decimal", "decimal", "pvalue", "decimal", "decimal", "decimal")
)
combined_ard$group_var[4L] <- NA_character_
combined_rows <- data.frame(
  variable = rep("CHG", 3L),
  label = c("Mean change", "Active vs Placebo", "Global p-value"),
  template = c("{mean}", "{estimate}", "{p.value}"),
  context = c("arm", "arm", "arm"),
  digits = c(2, 1, NA_real_),
  row_type = c("level", "level", "level")
)
combined_cells <- expand.grid(
  row = 1:3,
  column = c("active", "placebo", "contrast", "pvalue"),
  KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
combined_cells <- combined_cells[
  order(combined_cells$row, match(combined_cells$column,
    c("active", "placebo", "contrast", "pvalue"))), ]
combined_cells$group_var <- NA_character_
combined_cells$group_level <- NA_character_
combined_cells$blank <- TRUE
combined_cells$context <- NA_character_
combined_cells$strata_var <- NA_character_
combined_cells$strata_level <- NA_character_
combined_cells$template <- NA_character_
combined_cells$digits <- NA_real_
set_cell <- function(row, column, group_level, context, template = NA_character_,
                     digits = NA_real_, strata_var = "AVISIT",
                     strata_level = "Week 8") {
  i <- combined_cells$row == row & combined_cells$column == column
  combined_cells$group_var[i] <<- "TRT01A"
  combined_cells$group_level[i] <<- group_level
  combined_cells$blank[i] <<- FALSE
  combined_cells$context[i] <<- context
  combined_cells$strata_var[i] <<- strata_var
  combined_cells$strata_level[i] <<- strata_level
  combined_cells$template[i] <<- template
  combined_cells$digits[i] <<- digits
}
set_cell(1, "active", "Active", "arm")
set_cell(1, "placebo", "Placebo", "arm")
set_cell(2, "contrast", "Active vs Placebo", "contrast",
  "{estimate} ({ci_low}, {ci_high})", 2)
set_cell(3, "pvalue", NA_character_, "global", "{p.value}", 4)
combined_cells$group_var[combined_cells$row == 3L &
  combined_cells$column == "pvalue"] <- NA_character_
combined_labels <- c(active = "Active", placebo = "Placebo",
  contrast = "Active vs Placebo", pvalue = "P-value")
combined <- tbl_from_ard(combined_ard, combined_rows, column_labels = combined_labels,
  cells = combined_cells)
combined_ids <- names(combined$meta$headers)[-1L]
expect_identical(unname(combined$meta$headers), c(
  "Characteristic", "Active", "Placebo", "Active vs Placebo", "P-value"
))
expect_identical(combined$table_body[[combined_ids[1L]]], c("0.00", "", ""))
expect_identical(combined$table_body[[combined_ids[2L]]], c("NE", "", ""))
expect_identical(combined$table_body[[combined_ids[3L]]],
  c("", "-1.23 (-2.22, -0.12)", ""))
expect_identical(combined$table_body[[combined_ids[4L]]],
  c("", "", "0.0123"))
expect_true(methods::validObject(combined))
expect_identical(combined@state$cell_map$group_level[
  combined@state$cell_map$row == 2L &
    combined@state$cell_map$column == "contrast"
], "Active vs Placebo")
expect_true(methods::is(as_tinytable(combined), "tinytable"))
expect_true(grepl("0.0123", as_rtf(combined, decimal = FALSE), fixed = TRUE))
# The display is assembled in row order, while selected ARD records retain
# source order, key values, and unrounded numeric values.
expect_identical(combined$ard,
  `rownames<-`(combined_ard[c(1L, 2L, 4L, 5L, 6L, 7L), ], NULL))

# Every nonblank coordinate requires every placeholder under its exact key.
missing_cell_stat <- combined_ard[-6L, ]
expect_error(tbl_from_ard(missing_cell_stat, combined_rows,
  column_labels = combined_labels, cells = combined_cells),
  "mean|Missing statistic"
)
expect_error(tbl_from_ard(combined_ard[-1L, ], combined_rows,
  column_labels = combined_labels, cells = combined_cells),
  "ci_high|Missing statistic"
)
typo_cells <- combined_cells
typo_cells$template[typo_cells$row == 2L & typo_cells$column == "contrast"] <- "{estimat}"
expect_error(tbl_from_ard(combined_ard, combined_rows,
  column_labels = combined_labels, cells = typo_cells),
  "estimat|Missing statistic"
)
expect_error(tbl_from_ard(combined_ard, combined_rows, by = "TRT01A",
  column_labels = combined_labels, cells = combined_cells),
  "by.*NULL"
)

# Coordinates cover the full row-by-column grid exactly once; blank rows are
# permitted only as label rows.
blank_row <- rbind(combined_rows, transform(combined_rows[1L, ], label = "Empty heading",
  row_type = "level"))
blank_row_cells <- rbind(combined_cells, transform(combined_cells[combined_cells$row == 1L, ],
  row = 4L))
blank_row_cells$blank[blank_row_cells$row == 4L] <- TRUE
blank_row_cells$group_var[blank_row_cells$row == 4L] <- NA_character_
blank_row_cells$group_level[blank_row_cells$row == 4L] <- NA_character_
blank_row_cells$context[blank_row_cells$row == 4L] <- NA_character_
blank_row_cells$strata_var[blank_row_cells$row == 4L] <- NA_character_
blank_row_cells$strata_level[blank_row_cells$row == 4L] <- NA_character_
expect_error(tbl_from_ard(combined_ard, blank_row,
  column_labels = combined_labels, cells = blank_row_cells),
  "blank|empty|result"
)
expect_error(tbl_from_ard(combined_ard, combined_rows,
  column_labels = combined_labels, cells = combined_cells[-1L, ]),
  "coordinate|cell|missing|complete"
)
duplicate_coordinate <- rbind(combined_cells, combined_cells[1L, ])
expect_error(tbl_from_ard(combined_ard, combined_rows,
  column_labels = combined_labels, cells = duplicate_coordinate),
  "duplicate|coordinate|cell|once"
)
invalid_coordinate <- combined_cells
invalid_coordinate$row[1L] <- 0L
expect_error(tbl_from_ard(combined_ard, combined_rows,
  column_labels = combined_labels, cells = invalid_coordinate),
  "row|coordinate|cell|index"
)
expect_error(tbl_from_ard(combined_ard, combined_rows,
  column_labels = c(active = "Active"), cells = combined_cells),
  "column_labels|column|label"
)

# A label-only table may consist entirely of structural blanks and has no ARD.
empty_rows <- data.frame(
  variable = "section", label = "Safety summary", template = "",
  row_type = "label"
)
empty_cells <- data.frame(
  row = 1L, column = "heading", group_var = NA_character_,
  group_level = NA_character_, blank = TRUE
)
empty_table <- tbl_from_ard(combined_ard[0L, ], empty_rows,
  column_labels = c(heading = "Summary"), cells = empty_cells)
expect_identical(empty_table$table_body[[names(empty_table$meta$headers)[2L]]], "")
expect_identical(nrow(empty_table$ard), 0L)

# `cells = NULL` is the exact legacy path, including strict missing-key errors.
legacy_null <- tbl_from_ard(ard, rows, by = "arm", column_labels = labels,
  stub_label = "Outcome", cells = NULL)
expect_identical(legacy_null, tab)
expect_error(tbl_from_ard(absent, rows, by = "arm", column_labels = labels,
  cells = NULL), "p|Missing statistic")
