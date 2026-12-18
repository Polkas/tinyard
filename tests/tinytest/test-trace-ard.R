library(tinyard)

key_cols <- c("group_var", "group_level", "strata_var", "strata_level",
  "variable", "context", "stat_name")
key <- function(d) {
  do.call(paste, c(lapply(d[key_cols], function(x) {
    ifelse(is.na(x), "<NA>", paste0("=", x))
  }), sep = "\r"))
}

# Every nonempty result cell maps to existing ARD rows, and only those.
expect_traced <- function(tab) {
  cells <- trace_ard(tab)
  body <- tab$table_body
  expect_identical(names(cells), c("row", "column", key_cols, "stat_value"))
  expect_true(all(key(cells) %in% key(tab$ard)))
  expect_identical(cells$stat_value,
    tab$ard$stat_value[match(key(cells), key(tab$ard))])
  ids <- setdiff(names(body), c("variable", "row_type", "label"))
  shown <- do.call(rbind, lapply(ids, function(id) {
    data.frame(row = which(nzchar(body[[id]])), column = id)
  }))
  expect_identical(unique(paste(cells$row, cells$column)),
    paste(shown$row, shown$column))
  # The table ARD is in canonical order without stored row names.
  expect_identical(rownames(tab$ard), as.character(seq_len(nrow(tab$ard))))
  invisible(cells)
}
cell <- function(cells, row, column) {
  stats::setNames(
    cells$stat_value[cells$row == row & cells$column == column],
    cells$stat_name[cells$row == row & cells$column == column]
  )
}

# Summary tables: stacked continuous templates with several statistics per
# cell, categorical levels, missing rows, overall, n, p and differences.
demo <- adsl[c("TRT01A", "AGE", "SEX", "BMIBL")]
summary_ard <- ard_summary(demo, by = "TRT01A", overall = TRUE, p = TRUE,
  n = TRUE, difference = TRUE)
summary_tab <- tbl_summary(summary_ard, statistic = list(
  AGE = c("{n}", "{mean} ({sd})", Range = "{min}, {max}")
))
cells <- expect_traced(summary_tab)
body <- summary_tab$table_body
row <- which(body$variable == "AGE" & body$label == "Mean (SD)")
values <- cell(cells, row, "stat_1")
expect_identical(names(values), c("mean", "sd"))
expect_identical(body$stat_1[[row]],
  sprintf("%.1f (%.1f)", round(values[["mean"]], 1), round(values[["sd"]], 1)))
expect_true(all(cells$group_level[cells$column == "stat_0"] == "Overall"))
expect_identical(unique(cells$stat_name[cells$column == "p.value"]), "p.value")
expect_identical(unique(cells$stat_name[cells$column == "n"]), "n_nonmiss")
miss <- which(body$row_type == "missing")
expect_identical(unique(cells$stat_name[cells$row %in% miss]), "n_miss")
diff <- grep("^diff_", names(body), value = TRUE)[[1L]]
expect_identical(names(cell(cells, row - 1L, diff)), character())
age_label <- which(body$variable == "AGE" & body$row_type == "label")
expect_identical(names(cell(cells, age_label, diff)),
  c("estimate", "conf.low", "conf.high"))
# The table ARD follows the producer ARD order.
expect_true(!is.unsorted(match(key(summary_tab$ard), key(summary_ard))))

# Adverse events with grade rows and differences.
saf <- adsl[adsl$SAFFL == "Y", ]
ae_ard <- ard_ae(adae, by = "TRT01A", subject = "USUBJID", soc = "AEBODSYS",
  pt = "AEDECOD", population = saf, grade = "AESEV", difference = TRUE,
  reference = "Placebo")
ae <- tbl_ae(ae_ard)
cells <- expect_traced(ae)
values <- cell(cells, 1L, "stat_2")
expect_identical(names(values), c("n", "p"))
expect_identical(ae$table_body$stat_2[[1L]],
  sprintf("%d (%.1f%%)", as.integer(values[["n"]]), round(values[["p"]], 1)))
expect_true(!is.unsorted(match(key(ae$ard), key(ae_ard))))

# Laboratory shifts: parameter headings have no results.
lb <- adlb[adlb$AVISITN > 0, ]
lab_ard <- ard_lab_shift(lb, population = saf, by = "TRT01A",
  subject = "USUBJID", parameter = "PARAMCD", baseline = "BNRIND",
  post_baseline = "ANRIND", categories = c("LOW", "NORMAL", "HIGH"),
  post_rule = "max")
shift <- tbl_lab_shift(lab_ard)
cells <- expect_traced(shift)
headings <- which(shift$table_body$row_type == "label")
expect_false(any(cells$row %in% headings))

# tbl_from_ard()-based tables, with and without an explicit cell map.
fit <- stats::lm(mpg ~ wt + am, data = datasets::mtcars)
model <- tbl_model(ard_model(fit))
cells <- expect_traced(model)
expect_identical(names(cell(cells, 1L, "result_2")), c("conf.low", "conf.high"))
custom_ard <- data.frame(group_var = "ARM",
  group_level = rep(c("A", "B"), each = 3L), strata_var = NA_character_,
  strata_level = NA_character_, variable = "CHG", variable_label = "Change",
  context = "adjusted_mean", stat_name = c("estimate", "ci_low", "ci_high"),
  stat_label = "x", stat_value = c(-1.25, NA, 0.5, -3.5, -4.75, -2.25),
  fmt_fn = "decimal")
custom <- tbl_from_ard(custom_ard[6:1, ], data.frame(variable = "CHG",
  context = "adjusted_mean", label = "Mean (95% CI)",
  template = "{estimate} ({ci_low}, {ci_high})", digits = 1L), by = "ARM")
cells <- expect_traced(custom)
expect_identical(custom$table_body$result_2, "-1.3 (NE, 0.5)")
expect_identical(cells$group_level, rep(c("B", "A"), each = 3L))

# Person-time and stacked tables keep their maps, offset by stacked rows.
pop <- data.frame(id = c("a", "b", "c"), arm = c("A", "A", "B"),
  time = c(1, 2, 0.5))
pt <- tbl_person_time(ard_person_time(data.frame(id = "a"), pop, by = "arm",
  subject = "id", follow_up = "time", follow_up_unit = "years"))
cells <- expect_traced(pt)
first <- tbl_summary(ard_summary(demo[c("TRT01A", "AGE")], by = "TRT01A"))
second <- tbl_summary(ard_summary(demo[c("TRT01A", "SEX")], by = "TRT01A"))
stacked <- tbl_stack(first, second)
cells <- expect_traced(stacked)
expect_identical(cells$row[cells$variable == "SEX"] - nrow(first$table_body),
  trace_ard(second)$row)
expect_error(trace_ard(adsl), "tinyard object")

# Unavailable statistics display as "NE" in every builder.
one <- data.frame(arm = c("A", "B", "B"), x = c(3, 1, 2))
expect_identical(tbl_summary(ard_summary(one, by = "arm"))$table_body$stat_1,
  "3.0 (NE)")

# Safety tables reject unsupported formats and implausible counts.
bad <- ae_ard
bad$fmt_fn[bad$stat_name == "p" & !is.na(bad$group_level)][1L] <- "pct"
expect_error(tbl_ae(bad), "Unsupported `fmt_fn` `pct` for statistic `p`")
bad <- ae_ard
bad$stat_value[bad$stat_name == "p" & bad$context == "ae:any"][1L] <- 120
expect_error(tbl_ae(bad), "percentages `p` must be from 0 to 100")
bad <- ae_ard
bad$stat_value[bad$stat_name == "n" & bad$context == "ae:any"][1L] <- 1.5
expect_error(tbl_ae(bad), "counts `n` must be non-negative whole numbers")
bad <- lab_ard
bad$fmt_fn[bad$stat_name == "n" & startsWith(bad$context, "shift:")] <- "count"
expect_error(tbl_lab_shift(bad), "Unsupported `fmt_fn` `count` for statistic `n`")

# Fisher's exact test stores no statistic or parameter rows.
fisher <- ard_summary(demo[c("TRT01A", "SEX")], by = "TRT01A", p = TRUE,
  test = "fisher.test")
expect_identical(fisher$stat_name[fisher$context %in% "test"], "p.value")
expect_true(any(grepl("p-value", tbl_summary(fisher)$meta$headers)))
