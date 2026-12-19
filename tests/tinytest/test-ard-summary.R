artifact_data <- data.frame(
  arm = factor(c(rep("A", 4L), rep("B", 5L), NA),
    levels = c("B", "A", "Empty")
  ),
  score = c(2, 2, 2, NA, 1, 4, 8, 11, 15, 999),
  response = factor(c("Yes", "No", NA, "No", "Yes", "Yes", "Yes", "No",
    "Yes", "No"
  ), levels = c("Yes", "No", "Unused")),
  record_id = paste0("raw-record-sentinel-", seq_len(10L))
)
artifact_vars <- c("score", "response")
artifact_labels <- c(score = "Baseline score", response = "Response")
artifact_tests <- c(score = "t.test", response = "fisher.test")
artifact <- ard_summary(artifact_data,
  by = "arm", variables = artifact_vars, label = artifact_labels,
  overall = TRUE, p = TRUE, test = artifact_tests
)

# ard_summary() returns a plain ARD data frame without raw records.
expect_identical(class(artifact), "data.frame")
expect_null(tinyard:::.ard_wire_problem(artifact))
expect_false(grepl("raw-record-sentinel-",
  rawToChar(serialize(artifact, NULL, ascii = TRUE)), fixed = TRUE
))

# Design rows carry group order, N, variable order, type and category order.
design_rows <- function(ard, context, stat) {
  ard[ard$context == context & ard$stat_name == stat, ]
}
groups <- design_rows(artifact, "design:group", "N")
expect_identical(groups$group1_level, c("B", "A", "Empty"))
expect_identical(groups$stat_value, c(5, 4, 0))
expect_identical(design_rows(artifact, "design:group", "order")$stat_value,
  c(1, 2, 3))
expect_false("reference" %in% artifact$stat_name)
vars <- design_rows(artifact, "design:variable", "order")
expect_identical(vars$variable, artifact_vars)
expect_identical(vars$stat_label, unname(artifact_labels))
types <- design_rows(artifact, "design:variable", "continuous")
expect_identical(stats::setNames(types$stat_value, types$variable),
  c(score = 1, response = 0))
categories <- subset(artifact, variable == "response" & stat_name == "order" &
  context != "design:variable")
expect_identical(categories$context, c("Yes", "No", "Unused"))
expect_identical(categories$stat_value, c(1, 2, 3))

# Test annotations travel in the p-value row labels.
p_rows <- subset(artifact, context == "test" & stat_name == "p.value")
expect_identical(p_rows$stat_label,
  c("Welch Two Sample t-test", "Fisher's Exact Test for Count Data"))

# The full table is rebuilt from the ARD alone.
full_view <- tbl_summary(artifact)
expect_identical(full_view$table_body$label,
  c("Baseline score", "Missing", "Response", "Yes", "No", "Unused", "Missing"))
expect_identical(full_view$table_body$stat_0,
  c("5.6 (5.2)", "1", "", "5 (62.5%)", "3 (37.5%)", "0 (0.0%)", "1"))
expect_identical(full_view$table_body$stat_1,
  c("7.8 (5.5)", "0", "", "4 (80.0%)", "1 (20.0%)", "0 (0.0%)", "0"))
expect_identical(full_view$table_body$p.value,
  c("0.079 [1]", "", "0.464 [2]", "", "", "", ""))
expect_identical(names(full_view$table_body), c("variable", "row_type",
  "label", "stat_0", "stat_1", "stat_2", "stat_3", "p.value"))
expect_identical(full_view$meta$Ns,
  c(stat_1 = 5L, stat_2 = 4L, stat_3 = 0L, stat_0 = 9L))
expect_identical(full_view$meta$footnotes,
  c("[1] Welch Two Sample t-test", "[2] Fisher's Exact Test for Count Data"))
# The table keeps the selected results; design rows stay in the source ARD.
expect_false(any(grepl("^design", full_view$ard$context)))
expect_false("design" %in% full_view$ard$variable)

# overall_last places the pooled column after the treatment arms.
last_view <- tbl_summary(artifact, overall_last = TRUE)
expect_identical(names(last_view$table_body), c("variable", "row_type",
  "label", "stat_1", "stat_2", "stat_3", "stat_0", "p.value"))
expect_identical(last_view$table_body$stat_0, full_view$table_body$stat_0)

# Computed columns can be hidden; columns that were not computed cannot be shown.
hidden <- tbl_summary(artifact, overall = FALSE, p = FALSE)
expect_false(any(c("stat_0", "p.value") %in% names(hidden$table_body)))
plain <- ard_summary(artifact_data, by = "arm", variables = "score",
  label = artifact_labels["score"])
expect_identical(tbl_summary(plain)$table_body, hidden$table_body[1:2, ])
for (flag in c("overall", "p", "n", "difference")) {
  args <- stats::setNames(list(plain, TRUE), c("ard", flag))
  expect_error(do.call(tbl_summary, args),
    pattern = sprintf("`%s` results were not computed", flag))
}
expect_error(tbl_summary(plain, overall_last = TRUE), "`overall_last` requires")

# Saved ARDs (RDS and CSV) rebuild the same table.
reloaded <- local({
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path))
  saveRDS(artifact, path)
  readRDS(path)
})
expect_identical(tbl_summary(reloaded), full_view)
from_csv <- local({
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(artifact, path, row.names = FALSE)
  classes <- stats::setNames(rep("character", ncol(artifact)), names(artifact))
  classes[["stat_value"]] <- "numeric"
  utils::read.csv(path, colClasses = classes, na.strings = "NA")
})
expect_identical(tbl_summary(from_csv)$table_body, full_view$table_body)
# A plain read.csv() returns all-missing text columns as logical.
plain_csv <- local({
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path))
  utils::write.csv(artifact, path, row.names = FALSE)
  utils::read.csv(path)
})
expect_identical(tbl_summary(plain_csv)$table_body, full_view$table_body)

# Category text that looks like a layout context is still a result.
odd <- data.frame(g = rep(c("A", "B"), each = 5),
  x = c("design:foo", rep("y", 9)))
odd_tbl <- tbl_summary(ard_summary(odd, by = "g"))
expect_true("design:foo" %in% odd_tbl$table_body$label)
expect_error(ard_summary(transform(odd, x = "design:variable"), by = "g"),
  "reserved category level")
expect_error(ard_summary(data.frame(g = "A", design = 1), by = "g"),
  "reserved")

# Shuffled rows render in design order.
idx <- seq_len(nrow(artifact))
shuffled <- artifact[c(rev(idx[idx %% 2L == 0L]), idx[idx %% 2L == 1L]), ]
expect_identical(tbl_summary(shuffled)$table_body, full_view$table_body)

# A narrower view with another statistic, label, precision and missing policy.
quartiles <- tbl_summary(artifact,
  variables = "score", label = c(score = "Lower quartile"),
  statistic = "{q25}", digits = 3, missing = "no", overall = FALSE, p = FALSE
)
expect_identical(quartiles$table_body$label, "Lower quartile")
expect_identical(quartiles$table_body$stat_1, "4.000")

# Independent QC: only non-missing arms are eligible; Welch uses observed
# scores, and Fisher also drops unused arm and response levels.
eligible <- artifact_data[!is.na(artifact_data$arm), ]
a <- eligible$score[eligible$arm == "A"]
b <- eligible$score[eligible$arm == "B"]
fisher_data <- droplevels(eligible[!is.na(eligible$response), ])
reference_p <- c(
  score = stats::t.test(b, a, var.equal = FALSE)$p.value,
  response = stats::fisher.test(
    table(fisher_data$response, fisher_data$arm)
  )$p.value
)
expect_true(all(abs(p_rows$stat_value - reference_p[p_rows$variable]) <= 1e-10))

score_groups <- list(a, b, numeric(), c(a, b))
for (i in seq_along(score_groups)) {
  arm <- c("A", "B", "Empty", NA_character_)[[i]]
  values <- score_groups[[i]]
  observed <- values[!is.na(values)]
  rows <- subset(artifact,
    variable == "score" & context == "variable" & group1_level %in% arm
  )
  stats <- stats::setNames(rows$stat_value, rows$stat_name)
  expect_equal(unname(stats[c("N", "n", "n_miss")]),
    c(length(values), length(observed), sum(is.na(values)))
  )
  expect_identical(is.na(stats[["mean"]]), !length(observed))
  if (length(observed)) {
    expect_true(abs(stats[["mean"]] - mean(observed)) <= 1e-10)
    expect_true(abs(stats[["q25"]] -
      stats::quantile(observed, 0.25, type = 2, names = FALSE)) <= 1e-10)
  }
}

# Input that is not an ard_summary() ARD fails clearly.
expect_error(tbl_summary(artifact_data), "must be an ARD from `ard_summary\\(\\)`")
no_design <- artifact[!grepl("^design", artifact$context), ]
expect_error(tbl_summary(no_design), "no group design rows.*ard_summary")
expect_error(tbl_summary(ard_continuous(artifact_data, by = "arm",
  variables = "score")), "ard_summary")

# A missing result key is different from an existing result whose value is NA.
required <- with(artifact, which(
  group1 == "arm" & group1_level == "B" & variable == "score" &
    context == "variable" & stat_name == "mean"
))
expect_identical(length(required), 1L)
expect_error(tbl_summary(artifact[-required, ], statistic = list(score = "{mean}")),
  pattern = "missing required statistic `mean`")
extra <- artifact[required, ]
extra$stat_name <- "mystery"
expect_error(tbl_summary(rbind(artifact, extra)),
  pattern = "not described by its design rows")
# Hidden columns do not excuse undescribed results.
no_tests <- artifact[artifact$context != "test", ]
expect_identical(tbl_summary(no_tests)$table_body, tbl_summary(artifact,
  p = FALSE)$table_body)

# Group counts must agree with the results.
wrong_group_n <- artifact
wrong_group_n$stat_value[wrong_group_n$context == "design:group" &
  wrong_group_n$stat_name == "N"][1L] <- 6
expect_error(tbl_summary(wrong_group_n),
  pattern = "group counts do not agree")
wrong_overall_n <- artifact
wrong_overall_n$stat_value[is.na(wrong_overall_n$group1_level) &
  wrong_overall_n$variable == "score" &
  wrong_overall_n$stat_name == "N"] <- 999
expect_error(tbl_summary(wrong_overall_n),
  pattern = "group counts do not agree")

# Ungrouped summaries retain one design N but omit group selectors.
ungrouped <- ard_summary(artifact_data, variables = "score")
expect_false(any(grepl("^group", names(ungrouped))))
expect_identical(nrow(design_rows(ungrouped, "design:group", "N")), 1L)
expect_identical(names(tbl_summary(ungrouped)$table_body),
  c("variable", "row_type", "label", "stat_1"))
expect_error(ard_summary(artifact_data, variables = "score", p = TRUE),
  "require a grouping column")
expect_error(ard_summary(artifact_data, by = "arm", test = "t.test"),
  "`test` requires `p = TRUE`")

# A treatment named "Overall" is a different result key from pooled results.
# "variable" is also a valid categorical level, separate from missing counts.
literal <- data.frame(
  arm = c("Overall", "Control", "Control"),
  category = c("variable", "variable", NA_character_),
  empty = rep(NA_character_, 3L)
)
literal_ard <- ard_summary(literal, by = "arm", overall = TRUE)
literal_n <- subset(as.data.frame(literal_ard),
  variable == "category" & stat_name == "n")
expect_identical(literal_n$stat_value[is.na(literal_n$group1)], 2)
expect_identical(
  literal_n$stat_value[literal_n$group1_level %in% "Overall"], 1)
# The display refuses two columns headed "Overall"; dropping the pooled
# column keeps the literal treatment column.
expect_error(tbl_summary(literal_ard), "duplicate the pooled column header")
literal_view <- tbl_summary(literal_ard, overall = FALSE, missing = "always")
expect_identical(literal_view$table_body$stat_2, c("", "1 (100.0%)", "0", "", "1"))

# Zero source records can still produce keyed ARD for declared groups.
zero_records <- data.frame(arm = factor(character(), levels = c("A", "B")),
  score = numeric(), category = character())
zero_view <- tbl_summary(
  ard_summary(zero_records, by = "arm", overall = TRUE, n = TRUE),
  missing = "always"
)
expect_true(methods::validObject(zero_view))
expect_identical(as.numeric(zero_view$meta$Ns), c(0, 0, 0))
expect_identical(zero_view$table_body$n[zero_view$table_body$row_type == "label"],
  c("0", "0"))
expect_true(all(subset(zero_view$ard, stat_name == "n_miss")$stat_value == 0))
expect_true(all(is.na(subset(zero_view$ard, stat_name == "p_miss")$stat_value)))
expect_true(all(c("score", "category") %in% zero_view$ard$variable))

# Joint groups are distinct comparison groups, with the first `by` column
# controlling the table spanners. References are tuples in `by` order.
joint_summary_data <- data.frame(
  arm = factor(rep(c("A", "B"), each = 4L), levels = c("A", "B")),
  sex = factor(rep(c("F", "M"), 4L), levels = c("F", "M")),
  score = c(1, 3, 5, 7, 2, 4, 8, 10)
)
joint_summary <- ard_summary(joint_summary_data, by = c("arm", "sex"),
  difference = TRUE, reference = c("A", "F"))
joint_groups <- design_rows(joint_summary, "design:group", "N")
expect_identical(joint_groups$group1, rep("arm", 4L))
expect_identical(joint_groups$group2, rep("sex", 4L))
expect_identical(joint_groups$group1_level, c("A", "A", "B", "B"))
expect_identical(joint_groups$group2_level, c("F", "M", "F", "M"))
expect_identical(joint_groups$stat_value, c(2, 2, 2, 2))
expect_false(any(joint_summary$context == "design:by"))
expect_identical(
  subset(joint_summary, context == "difference" &
    stat_name == "estimate" & group1_level == "A" & group2_level == "M")$stat_value,
  2
)
single_arm <- ard_summary(
  joint_summary_data[joint_summary_data$arm == "A", ],
  by = "sex", difference = TRUE, reference = "F"
)
expect_identical(
  subset(joint_summary, context == "difference" &
    stat_name == "estimate" & group1_level == "A" & group2_level == "M")$stat_value,
  subset(single_arm, context == "difference" &
    stat_name == "estimate")$stat_value
)
joint_table <- tbl_summary(joint_summary)
expect_identical(names(joint_table$meta$spanners), c("A", "B"))
expect_identical(unname(joint_table$meta$spanners[[1L]]),
  c("stat_1", "stat_2"))
expect_identical(joint_table$meta$headers[c("stat_1", "stat_2")],
  c(stat_1 = "F\n(N = 2)", stat_2 = "M\n(N = 2)"))
expect_identical(joint_table$meta$headers[["diff_2"]],
  "Difference (95% CI)\nA / M vs A / F")
expect_error(ard_summary(joint_summary_data, by = c("arm", "sex"),
  difference = TRUE), "explicit")
expect_error(ard_summary(joint_summary_data, by = c("arm", "sex"),
  difference = TRUE, reference = c("F", "A")), "reference")
joint_default <- ard_summary(joint_summary_data, by = c("arm", "sex"))
expect_false(any(c("arm", "sex") %in% design_rows(
  joint_default, "design:variable", "order"
)$variable))

# Pair columns scale with `by`; pooled results have no tuple at any position.
three_by <- ard_summary(transform(joint_summary_data, site = "Site / 1"),
  by = c("arm", "sex", "site"), variables = "score",
  overall = TRUE, difference = TRUE, reference = c("A", "F", "Site / 1"))
group_pairs <- c("group1", "group1_level", "group2", "group2_level",
  "group3", "group3_level")
expect_identical(head(names(three_by), 6L), group_pairs)
pooled <- subset(three_by, context == "variable" & stat_name == "N" &
  is.na(group1))
expect_identical(pooled$stat_value, 8)
expect_true(all(is.na(pooled[group_pairs])))
compare <- subset(three_by, context == "difference" & stat_name == "estimate")
expect_identical(compare$group1_level, c("A", "B", "B"))
expect_identical(compare$group2_level, c("M", "F", "M"))
expect_identical(compare$group3, rep("site", 3L))
expect_identical(compare$group3_level, rep("Site / 1", 3L))
expect_false(any(three_by$context == "design:by"))

# Strata: each stratum is the analysis of its subset, with stratum keys.
st_data <- data.frame(
  arm = factor(rep(c("A", "B"), 12L), levels = c("A", "B", "C")),
  visit = rep(c("V1", "V2", NA), each = 8L),
  score = c(1:8, seq(2, 16, 2), c(3, 5, 7, 9, 11, 13, 15, 17)),
  grp = factor(rep(c("x", "y"), each = 2L, length.out = 24L))
)
st <- ard_summary(st_data,
  by = "arm", strata = "visit", variables = c("score", "grp"),
  p = TRUE, difference = TRUE, reference = "A"
)
expect_true(all(c("strata1", "strata1_level") %in% names(st)))
expect_identical(unique(st$strata1_level), c("V1", "V2", NA))
expect_false(anyDuplicated(tinyard:::.ard_wire_keys(st)) > 0L)
v2 <- ard_summary(st_data[st_data$visit %in% "V2", ],
  by = "arm", variables = c("score", "grp"),
  p = TRUE, difference = TRUE, reference = "A"
)
got <- st[st$strata1_level %in% "V2" & st$context != "design:strata", setdiff(names(st), c(
  "strata1", "strata1_level"
))]
rownames(got) <- NULL
expect_equal(got, v2)
# Empty arm keeps N = 0 within every stratum.
big_n <- st[st$context == "design:group" & st$stat_name == "N" &
  st$group1_level == "C", ]
expect_identical(nrow(big_n), 3L)
expect_true(all(unlist(big_n$stat_value) == 0))

expect_error(ard_summary(st_data, by = "arm", strata = "arm",
  variables = "score"), "different columns")
expect_error(ard_summary(st_data, by = "arm", strata = "visit",
  variables = c("score", "visit")))
tiny <- st_data[c(1:3, 9:24), ]
expect_error(ard_summary(tiny, by = "arm", strata = "visit",
  variables = "score", p = TRUE, test = c(score = "t.test")),
  "stratum visit = \"V1\"")

# No observed strata: keep the same typed empty ARD as other producers.
empty_data <- data.frame(site = character(), visit = character(), score = numeric())
empty_strata <- ard_summary(empty_data, strata = c("site", "visit"),
  variables = "score")
expect_identical(empty_strata, ard_continuous(empty_data,
  strata = c("site", "visit"), variables = "score"))
expect_error(tbl_summary(empty_strata), "no rows to display")

# The table nests stratum headings, drops unequal N, and traces strata.
st_tab <- tbl_summary(st)
uneven_tab <- tbl_summary(ard_summary(st_data[-1L, ],
  by = "arm", strata = "visit", variables = "score"
))
body <- st_tab$table_body
heads <- body$label[body$variable == "visit"]
expect_identical(heads, c("visit: V1", "visit: V2", "visit: Missing"))
expect_identical(length(uneven_tab$meta$Ns), 0L)
expect_false(any(grepl("N =", unlist(uneven_tab$meta$headers))))
cells <- trace_ard(st_tab)
row_v2 <- which(body$label == "visit: V2") + 1L
expect_identical(unique(cells$strata1_level[cells$row == row_v2]), "V2")

even <- st_data[!is.na(st_data$visit), ]
even_tab <- tbl_summary(ard_summary(even,
  by = "arm", strata = "visit", variables = "score"
))
expect_equal(unname(even_tab$meta$Ns), c(4, 4, 0))
expect_identical(unname(st_tab$meta$headers[["stat_1"]]), "A\n(N = 4)")

# Joint `by` with two strata keeps both stratum pairs and nested headings.
st_data$site <- rep(c("S1", "S2"), length.out = 24L)
joint <- ard_summary(st_data[!is.na(st_data$visit), ],
  by = c("arm", "grp"), strata = c("visit", "site"), variables = "score"
)
expect_true(all(c("strata2", "strata2_level") %in% names(joint)))
joint_body <- tbl_summary(joint)$table_body
expect_identical(sum(joint_body$variable == "site"), 4L)
