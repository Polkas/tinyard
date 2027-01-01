# Safety tables: ard_ae()/ard_lab_shift() compute, tbl_ae()/tbl_lab_shift()
# only display the ARD.
safety_ard_parity <- function(actual, expected) {
  qc <- compare_ard(actual, expected, tolerance = 1e-10)
  expect_true(qc$ok)
}

safety_values <- function(ard, arm, contexts, stat) {
  rows <- subset(ard, group1_level %in% arm & stat_name == stat)
  i <- match(contexts, rows$context)
  expect_false(anyNA(i))
  rows$stat_value[i]
}

safety_results <- function(x) {
  out <- subset(x, context != "design:group" & stat_name != "order")
  rownames(out) <- NULL
  out
}

safety_shuffle <- function(ard) {
  i <- seq_len(nrow(ard))
  ard[c(rev(i[i %% 2L == 0L]), i[i %% 2L == 1L]), ]
}

# The group universe comes from the full safety population, not each stratum.
gap_pop <- data.frame(id = 1:4, arm = c("A", "A", "B", "B"),
  site = c("X", "X", "Y", "Y"), region = c("E", "E", "W", "W"))
gap_events <- data.frame(id = c(1L, 3L), soc = "Skin", pt = "Rash")
for (as_factor in c(FALSE, TRUE)) {
  population <- gap_pop
  if (as_factor) population$arm <- factor(population$arm, levels = c("A", "B"))
  for (by in list("arm", c("arm", "region"))) {
    if (as_factor && length(by) > 1L) next
    gap_ard <- ard_ae(gap_events, population, by = by, strata = "site",
      subject = "id", soc = "soc", pt = "pt")
    group_n <- subset(gap_ard, context == "design:group" & stat_name == "N")
    expect_equal(group_n$stat_value, c(2, 0, 0, 2))
    expect_identical(group_n$group1_level, rep(c("A", "B"), 2))
    if (length(by) == 2L) {
      expect_identical(group_n$group2_level, rep(c("E", "W"), 2))
    }
    gap_table <- tbl_ae(gap_ard)
    any_rows <- grepl("Any adverse event", gap_table$table_body$label)
    expect_identical(gap_table$table_body$stat_1[any_rows], c("1 (50.0%)", "0"))
    expect_identical(gap_table$table_body$stat_2[any_rows], c("0", "1 (50.0%)"))
    expect_identical(tbl_ae(gap_ard, min_pct = 1)$table_body,
      gap_table$table_body)
  }
}

# Mixed factor and character joint groups retain the global declared grid,
# including groups absent from a stratum, and retain traceable differences.
gap_factor <- gap_pop
gap_factor$arm <- factor(gap_factor$arm, levels = c("B", "A"))
joint_gap <- ard_ae(gap_events, gap_factor, by = c("arm", "region"),
  strata = "site", subject = "id", soc = "soc", pt = "pt",
  difference = TRUE, reference = c("A", "E"))
joint_n <- subset(joint_gap, context == "design:group" & stat_name == "N")
expect_identical(joint_n$group1_level, rep(c("B", "B", "A", "A"), 2))
expect_identical(joint_n$group2_level, rep(c("E", "W", "E", "W"), 2))
expect_equal(joint_n$stat_value, c(0, 0, 2, 0, 0, 2, 0, 0))
joint_table <- tbl_ae(joint_gap)
expect_true(all(c("stat_1", "stat_2", "stat_3", "stat_4") %in%
  names(joint_table$table_body)))
expect_true(all(trace_ard(joint_table)$strata1_level %in% c("X", "Y")))
gap_path <- tempfile(fileext = ".csv")
write_ard_csv(joint_gap, gap_path)
expect_identical(tbl_ae(read_ard_csv(gap_path))$table_body,
  joint_table$table_body)
unlink(gap_path)

# Graded adverse event tables nest maximum-grade rows under each term.
pop <- data.frame(id = 1:4, arm = c("A", "A", "B", "B"))
ev <- data.frame(
  id = c(1L, 1L, 2L, 3L, 3L), soc = "Skin",
  pt = c("Rash", "Itch", "Rash", "Rash", "Rash"),
  grade = factor(c("Grade 1", "Grade 3", "Grade 2", NA, "Grade 2"),
    levels = c("Grade 1", "Grade 2", "Grade 3")
  )
)
graded <- ard_ae(ev, by = "arm", subject = "id", soc = "soc", pt = "pt",
  population = pop, grade = "grade")
tab <- tbl_ae(graded)
expect_true(inherits(tab, "tinyard"))
expect_identical(tab$ard, safety_results(graded))

# Design rows: one group row set per arm and one order row per table row.
groups <- subset(graded, context == "design:group")
expect_identical(groups$group1_level, rep(c("A", "B"), each = 2L))
expect_identical(groups$stat_name, rep(c("order", "N"), 2L))
expect_equal(groups$stat_value, c(1, 2, 2, 2))
order <- subset(graded, stat_name == "order" & is.na(group1))
expect_equal(order$stat_value, seq_len(nrow(tab$table_body)))
expect_identical(order$context, unique(graded$context[graded$stat_name == "n"]))
expect_identical(order$stat_label[1:5],
  c("Any adverse event", "Grade 1", "Grade 2", "Grade 3", "(Missing)"))

# Row roles come from contexts; grade rows are indented with no-break spaces.
body <- tab$table_body
is_grade <- grepl(":grade:", order$context, fixed = TRUE)
is_pt <- startsWith(order$context, "ae:pt:") & !is_grade
expect_identical(body$row_type, ifelse(is_grade | is_pt, "level", "label"))
indent <- strrep("\u00a0", 4L)
expect_identical(body$label[is_grade], paste0(indent, order$stat_label[is_grade]))
expect_identical(body$label[!is_grade], order$stat_label[!is_grade])
# Subject 3 has a missing and a grade 2 Rash record: maximum is grade 2.
rash <- "ae:pt:4:Skin4:Rash"
cells <- body$stat_2[match(paste0(rash, ":grade:", c("7:Grade 2", "-")),
  order$context)]
expect_identical(cells, c("1 (50.0%)", "0 (0.0%)"))
expect_identical(body$stat_1[match(paste0(rash, ":grade:7:Grade 1"),
  order$context)], "1 (50.0%)")
ungraded <- ard_ae(ev, by = "arm", subject = "id", soc = "soc", pt = "pt",
  population = pop)
expect_identical(ungraded, ard_ae(ev, by = "arm", subject = "id", soc = "soc",
  pt = "pt", population = pop, grade = NULL))
expect_false(any(grepl("\u00a0", tbl_ae(ungraded)$table_body$label)))

# Hand computation: n (p%) from deduplicated subjects and population N.
any_n <- tapply(pop$id %in% ev$id, pop$arm, sum)
expect_identical(body$stat_1[[1L]], sprintf("%d (%.1f%%)", any_n[["A"]],
  100 * any_n[["A"]] / 2))

# Display-only API: wrong inputs fail naming the producer.
expect_error(tbl_ae(ev), "ard_ae")
expect_error(tbl_ae(list()), "ard_ae")
expect_error(tbl_ae(safety_results(graded)), "ard_ae")
expect_error(tbl_ae(graded[graded$context != "design:group", ]), "ard_ae")
expect_error(tbl_lab_shift(graded), "ard_lab_shift")
expect_error(tbl_ae(ard_categorical(pop, variables = "arm")), "ard_ae")
expect_error(tbl_ae(graded, difference = TRUE), "difference = TRUE")
expect_error(tbl_ae(graded, difference_digits = 2), "difference_digits")
expect_error(ard_ae(ev, by = "arm", subject = "id", soc = "soc", pt = "pt",
  population = pop, reference = "A"), "difference = TRUE")
expect_error(ard_ae(ev, subject = "id", soc = "soc", pt = "pt",
  population = pop, difference = TRUE), "at least two")
expect_error(ard_ae(ev, by = "arm", subject = "id", soc = "soc", pt = "pt",
  population = pop, difference = TRUE, reference = "Z"), "reference")

# The ARD alone rebuilds the table, in any row order.
expect_identical(tbl_ae(safety_shuffle(graded))$table_body, body)
missing_n <- with(graded, which(group1_level %in% "B" & context == rash &
  stat_name == "n"))
expect_error(tbl_ae(graded[-missing_n, ]), "lacks results")
wrong_total <- graded
i <- which(wrong_total$stat_name == "N" & wrong_total$context == "ae:any")[1L]
wrong_total$stat_value[[i]] <- wrong_total$stat_value[[i]] + 1
expect_error(tbl_ae(wrong_total), "denominators do not match")

# Unstratified table without by: one "Overall" column.
overall <- tbl_ae(ard_ae(ev, subject = "id", soc = "soc", pt = "pt",
  population = pop))
expect_identical(names(overall$meta$Ns), "stat_1")
expect_identical(overall$table_body$stat_1[[1L]], "3 (75.0%)")

# Population-based denominators, empty arms, and positional order.
ids <- paste0("raw-safety-subject-", 1:5)
safety_pop <- data.frame(
  id = ids[c(1, 1, 2:5)],
  arm = factor(c(rep("Active", 4L), "Control", "Control"),
    levels = c("Control", "Active", "Empty")
  )
)
arm_n <- c(Control = 2L, Active = 3L, Empty = 0L)
events <- data.frame(
  id = ids[c(1, 1, 1, 2, 2)],
  soc = "Skin",
  pt = factor(c(rep("Rash", 4L), "Itch"), levels = c("Itch", "Rash")),
  grade = c(1L, 3L, 3L, NA_integer_, 1L)
)
ae_ard <- ard_ae(events, by = "arm", subject = "id", soc = "soc", pt = "pt",
  population = safety_pop, sort = "frequency", grade = "grade")
expect_identical(ae_ard, ard_ae(events, safety_pop, by = "arm", subject = "id", soc = "soc",
  pt = "pt", sort = "frequency", grade = "grade"))
path <- tempfile(fileext = ".rds")
saveRDS(ae_ard, path)
ae_view <- tbl_ae(readRDS(path))
unlink(path)
expect_identical(unname(ae_view$meta$Ns), unname(arm_n))
rash_grades <- paste0(rash, ":grade:", c("1:1", "1:3", "-"))
ae_cells <- c("ae:any", "ae:soc:4:Skin", rash, rash_grades)
expect_equal(safety_values(ae_ard, "Active", ae_cells, "n"), c(2, 2, 2, 0, 1, 1))
expect_equal(safety_values(ae_ard, "Active", ae_cells, "N"), rep(3, 6))
expect_equal(safety_values(ae_ard, "Control", ae_cells, "p"), rep(0, 6))
expect_identical(safety_values(ae_ard, "Empty", "ae:any", "p"), NA_real_)
expect_identical(ae_view$table_body$stat_1[[1L]], "0 (0.0%)")
expect_identical(ae_view$table_body$stat_3[[1L]], "0")

# Treatment differences are computed by ard_ae() and only shown by tbl_ae().
diff_ard <- ard_ae(events, by = "arm", subject = "id", soc = "soc",
  pt = "pt", population = safety_pop, sort = "frequency", grade = "grade",
  difference = TRUE, reference = "Control", method = "wald")
reference <- subset(diff_ard, context == "design:group" &
  stat_name == "reference")
expect_equal(reference$stat_value, c(1, 0, 0))
safety_ard_parity(safety_results(
  diff_ard[!startsWith(diff_ard$context, "difference:"), ]),
  safety_results(ae_ard))
ae_diff <- tbl_ae(diff_ard)
expect_identical(names(ae_diff$table_body),
  c("variable", "row_type", "label", "stat_1", "stat_2", "stat_3",
    "diff_2", "diff_3"))
expect_identical(unname(ae_diff$meta$headers[c("diff_2", "diff_3")]),
  c("Difference (95% CI)\nActive vs Control",
    "Difference (95% CI)\nEmpty vs Control"))
expect_true(any(grepl("Wald", ae_diff$meta$footnotes, fixed = TRUE)))
expect_identical(ae_diff$table_body$diff_3[[1L]], "NE")
expect_identical(tbl_ae(diff_ard, difference = FALSE)$table_body,
  ae_view$table_body)
expect_identical(
  tbl_ae(diff_ard, difference_digits = 2)$table_body$diff_2[[1L]],
  "66.67 (13.32, 120.01)")
risk <- 1 / 3 # one Grade 3 Rash subject in Active, zero of two in Control
half <- stats::qnorm(0.975) * sqrt(risk * (1 - risk) / 3)
actual <- vapply(c("estimate", "conf.low", "conf.high"), function(stat) {
  safety_values(diff_ard, "Active",
    paste0("difference:", rash_grades[[2L]]), stat)
}, numeric(1))
expect_true(all(abs(actual - 100 * c(risk, risk - half, risk + half)) <= 1e-10))
expect_true(all(startsWith(setdiff(ae_diff$ard$context, ae_ard$context),
  "difference:")))

# Newcombe hybrid-score intervals from aggregate counts.
newcombe <- ard_ae(events, by = "arm", subject = "id", soc = "soc",
  pt = "pt", population = safety_pop, grade = "grade", difference = TRUE,
  reference = "Control", method = "newcombe", conf.level = 0.9)
z <- qnorm(0.95)
wilson_ref <- function(n, N) {
  p <- n / N
  center <- (p + z^2 / (2 * N)) / (1 + z^2 / N)
  half <- z * sqrt(p * (1 - p) / N + z^2 / (4 * N^2)) / (1 + z^2 / N)
  c(p = p, low = max(0, center - half), high = min(1, center + half))
}
active_ci <- wilson_ref(1, 3)
control_ci <- wilson_ref(0, 2)
delta <- active_ci[["p"]] - control_ci[["p"]]
hybrid <- 100 * c(
  delta,
  delta - sqrt((active_ci[["p"]] - active_ci[["low"]])^2 +
    (control_ci[["high"]] - control_ci[["p"]])^2),
  delta + sqrt((active_ci[["high"]] - active_ci[["p"]])^2 +
    (control_ci[["p"]] - control_ci[["low"]])^2)
)
actual_newcombe <- vapply(c("estimate", "conf.low", "conf.high"), function(stat) {
  safety_values(newcombe, "Active",
    paste0("difference:", rash_grades[[2L]]), stat)
}, numeric(1))
expect_true(all(abs(actual_newcombe - hybrid) <= 1e-10))
nc_tab <- tbl_ae(newcombe)
expect_true(any(grepl("Newcombe hybrid score", nc_tab$meta$footnotes,
  fixed = TRUE)))
expect_true(any(grepl("90% CI", nc_tab$meta$footnotes, fixed = TRUE)))
expect_true(grepl("^Difference \\(90% CI\\)", nc_tab$meta$headers[["diff_2"]]))
empty_ae <- subset(newcombe, group1_level == "Empty" &
  context == "difference:ae:any" &
  stat_name %in% c("estimate", "conf.low", "conf.high"))
expect_true(nrow(empty_ae) == 3L && all(is.na(empty_ae$stat_value)))

# Categorical ADaM shift (BNRIND -> ANRIND) reconciles with table().
lev <- c("LOW", "NORMAL", "HIGH")
lb <- data.frame(
  id = c("a", "b", "c", "d"), arm = "A", par = "ALT",
  BNRIND = c("NORMAL", "LOW", "HIGH", "NORMAL"),
  ANRIND = c("HIGH", "NORMAL", "", "NORMAL")
)
lpop <- data.frame(id = c("a", "b", "c", "d", "e"), arm = "A")
cat_shift <- ard_lab_shift(lb, lpop, "arm", subject = "id",
  parameter = "par", baseline = "BNRIND", post_baseline = "ANRIND",
  categories = lev)
n <- subset(cat_shift, stat_name == "n")$stat_value
manual <- table(factor(lb$BNRIND, lev), factor(lb$ANRIND, lev))
# Baseline-major cells; the 4th category of each axis is "Missing".
expect_equal(matrix(n, 4, byrow = TRUE)[1:3, 1:3], unclass(manual),
  check.attributes = FALSE)
expect_identical(n[c(12, 16)], c(1, 1)) # blank ANRIND; subject e absent
expect_error(
  ard_lab_shift(transform(lb, ANRIND = "ABNORMAL"), lpop, "arm",
    subject = "id", parameter = "par", baseline = "BNRIND",
    post_baseline = "ANRIND", categories = lev),
  "ABNORMAL"
)
lab_order <- subset(cat_shift, stat_name == "order" & is.na(group1))
expect_identical(lab_order$variable, rep("ALT", 16L))
expect_identical(lab_order$stat_label[[1L]], "LOW -> LOW")
lab_tab <- tbl_lab_shift(cat_shift)
expect_identical(lab_tab$table_body$label[1:2], c("ALT", "LOW -> LOW"))
expect_identical(lab_tab$table_body$row_type[1:2], c("label", "level"))
expect_identical(lab_tab$table_body$stat_1[1:2], c("", "0 (0.0%)"))
expect_identical(lab_tab$ard, safety_results(cat_shift))
expect_error(tbl_ae(cat_shift), "ard_ae")
expect_error(tbl_lab_shift(lb), "ard_lab_shift")

# Two parameters: one heading per parameter block.
lb2 <- rbind(lb, transform(lb, par = "AST"))
two <- tbl_lab_shift(ard_lab_shift(lb2, lpop, "arm", subject = "id",
  parameter = "par", baseline = "BNRIND", post_baseline = "ANRIND",
  categories = lev))
heads <- two$table_body$label[two$table_body$row_type == "label"]
expect_identical(heads, c("ALT", "AST"))
expect_identical(nrow(two$table_body), 34L)

# Every lab transition, with population denominators and empty arms.
labs <- data.frame(
  id = ids[c(1, 1, 2:4)],
  param = "ALT",
  base = c("Normal", "Normal", "", "Normal", "Low"),
  post = c("Low", "High", "Low", NA_character_, "Normal")
)
categories <- c("Low", "Normal", "High")
lab_args <- list(data = labs, population = safety_pop, by = "arm",
  subject = "id", parameter = "param", baseline = "base",
  post_baseline = "post", categories = categories, post_rule = "max"
)
lab_ard <- do.call(ard_lab_shift, lab_args)
lab_view <- tbl_lab_shift(safety_shuffle(lab_ard))
expect_identical(lab_view$table_body, tbl_lab_shift(lab_ard)$table_body)
expect_identical(unname(lab_view$meta$Ns), unname(arm_n))
states <- c(categories, "Missing")
parts <- c("3:Low", "6:Normal", "4:High", "-")
lab_cells <- paste0("shift:3:ALT", rep(parts, each = 4L), rep(parts, 4L))
base <- factor(c("Normal", "Missing", "Normal", "Low", "Missing"), states)
post <- factor(c("High", "Low", "Missing", "Normal", "Missing"), states)
subject_arm <- c(rep("Active", 3L), "Control", "Control")
for (arm in names(arm_n)) {
  keep <- subject_arm == arm
  count <- as.vector(t(table(base[keep], post[keep])))
  N <- arm_n[[arm]]
  expect_equal(safety_values(lab_ard, arm, lab_cells, "n"), count)
  expect_equal(safety_values(lab_ard, arm, lab_cells, "N"), rep(N, 16))
  percent <- safety_values(lab_ard, arm, lab_cells, "p")
  if (N == 0L) {
    expect_identical(percent, rep(NA_real_, 16))
  } else {
    expect_true(all(abs(percent - 100 * count / N) <= 1e-10))
  }
}
missing_p <- with(lab_ard, which(group1_level %in% "Active" &
  context == "shift:3:ALT6:Normal-" & stat_name == "p"))
expect_error(tbl_lab_shift(lab_ard[-missing_p, ]), "lacks results")

# Empty lab shift keeps the parameter column for its single heading.
lab_args$data <- labs[FALSE, ]
empty_ard <- do.call(ard_lab_shift, lab_args)
empty_order <- subset(empty_ard, stat_name == "order" & is.na(group1))
expect_identical(empty_order$variable, "param")
expect_identical(empty_order$context, "lab:empty")
empty_lab <- tbl_lab_shift(empty_ard)
expect_identical(empty_lab$table_body$label, "No parameters to summarize")
expect_identical(empty_lab$table_body$variable, "param")
expect_identical(unname(empty_lab$meta$Ns), unname(arm_n))
expect_identical(nrow(empty_lab$ard), 0L)

# Multiple by columns define joint groups, not separate analysis strata.
# Factor levels retain empty combinations and population rows set all Ns.
joint_pop <- data.frame(
  id = c("j1", "j2", "j3"),
  arm = factor(c("Control", "Control", "Active"),
    levels = c("Control", "Active")),
  region = factor(c("East", "West", "West"), levels = c("East", "West"))
)
joint_events <- data.frame(
  id = c("j1", "j1", "j3"),
  arm = factor(c("Control", "Control", "Active"),
    levels = levels(joint_pop$arm)),
  region = factor(c("East", "East", "West"),
    levels = levels(joint_pop$region)),
  soc = "Skin", pt = c("Rash", "Itch", "Rash")
)
joint_ae <- ard_ae(joint_events, joint_pop, by = c("arm", "region"),
  subject = "id", soc = "soc", pt = "pt", difference = TRUE,
  reference = c("Control", "East"), method = "wald")
joint_arms <- c("Control", "Control", "Active", "Active")
joint_regions <- c("East", "West", "East", "West")
joint_group_n <- subset(joint_ae, context == "design:group" &
  stat_name == "N")
expect_identical(joint_group_n$group1, rep("arm", 4L))
expect_identical(joint_group_n$group2, rep("region", 4L))
expect_identical(joint_group_n$group1_level, joint_arms)
expect_identical(joint_group_n$group2_level, joint_regions)
expect_identical(joint_group_n$stat_value, c(1, 1, 0, 1))
joint_value <- function(x, stat) {
  vapply(seq_along(joint_arms), function(i) {
    rows <- subset(x, group2_level %in% joint_regions[[i]])
    safety_values(rows, joint_arms[[i]], "ae:any", stat)
  }, numeric(1))
}
expect_identical(joint_value(joint_ae, "n"), c(1, 0, 0, 1))
expect_identical(joint_value(joint_ae, "N"), c(1, 1, 0, 1))
joint_reference <- subset(joint_ae, context == "design:group" &
  stat_name == "reference")
expect_identical(joint_reference$stat_value, c(1, 0, 0, 0))
expect_false(any(joint_ae$context == "design:by"))
joint_ae_table <- tbl_ae(joint_ae, difference = FALSE)
expect_identical(names(joint_ae_table$meta$spanners), c("Control", "Active"))
expect_identical(joint_ae_table$meta$headers[c("stat_1", "stat_2")],
  c(stat_1 = "East\n(N = 1)", stat_2 = "West\n(N = 1)"))
expect_error(ard_ae(joint_events, joint_pop, by = c("arm", "region"),
  subject = "id", soc = "soc", pt = "pt", difference = TRUE),
  "explicit")
expect_error(ard_ae(joint_events, joint_pop, by = c("arm", "region"),
  subject = "id", soc = "soc", pt = "pt", difference = TRUE,
  reference = "Control"), "reference")
bad_joint_event <- joint_events
bad_joint_event$region[[1L]] <- "West"
expect_error(ard_ae(bad_joint_event, joint_pop, by = c("arm", "region"),
  subject = "id", soc = "soc", pt = "pt"), "agree with `population`")

# Lab transitions use the same joint population grouping and denominator.
joint_labs <- data.frame(
  id = joint_pop$id, arm = joint_pop$arm, region = joint_pop$region,
  param = "ALT", base = c("Normal", "High", "Normal"),
  post = c("High", "Normal", "Normal")
)
joint_lab <- ard_lab_shift(joint_labs, joint_pop,
  by = c("arm", "region"), subject = "id", parameter = "param",
  baseline = "base", post_baseline = "post",
  categories = c("Normal", "High"))
joint_shift <- subset(joint_lab, startsWith(context, "shift:") &
  stat_name == "n")
joint_shift_groups <- unique(joint_shift[c("group1_level", "group2_level")])
expect_identical(joint_shift_groups$group1_level, joint_arms)
expect_identical(joint_shift_groups$group2_level, joint_regions)
expect_identical(vapply(seq_along(joint_arms), function(i) {
  sum(subset(joint_shift, group1_level == joint_arms[[i]] &
    group2_level == joint_regions[[i]])$stat_value)
}, numeric(1)), c(1, 1, 0, 1))
joint_lab_n <- subset(joint_lab, startsWith(context, "shift:") &
  stat_name == "N")
expect_identical(vapply(seq_along(joint_arms), function(i) {
  unique(subset(joint_lab_n, group1_level == joint_arms[[i]] &
    group2_level == joint_regions[[i]])$stat_value)
}, numeric(1)), c(1, 1, 0, 1))
joint_lab_table <- tbl_lab_shift(joint_lab)
expect_identical(names(joint_lab_table$meta$spanners),
  c("Control", "Active"))
empty_joint_lab <- tbl_lab_shift(ard_lab_shift(joint_labs[FALSE, ], joint_pop,
  by = c("arm", "region"), subject = "id", parameter = "param",
  baseline = "base", post_baseline = "post", categories = c("Normal", "High")))
expect_identical(empty_joint_lab$meta$headers, joint_lab_table$meta$headers)
expect_identical(empty_joint_lab$meta$spanners, joint_lab_table$meta$spanners)
bad_joint_lab <- joint_labs
bad_joint_lab$region[[1L]] <- "West"
expect_error(ard_lab_shift(bad_joint_lab, joint_pop,
  by = c("arm", "region"), subject = "id", parameter = "param",
  baseline = "base", post_baseline = "post",
  categories = c("Normal", "High")), "agree with `population`")

# Strata: population assigns each subject one stratum; every stratum equals
# the unstratified analysis of its subjects, shown as one block per stratum.
st_pop <- data.frame(id = paste0("s", 1:8),
  arm = factor(rep(c("A", "B"), 4L), levels = c("A", "B")),
  sex = factor(rep(c("M", "F"), each = 4L), levels = c("M", "F")))
st_ev <- data.frame(id = c("s1", "s1", "s2", "s5", "s8"),
  soc = c("Skin", "Skin", "Gut", "Gut", "Skin"),
  pt = c("Rash", "Itch", "Pain", "Pain", "Rash"))
st_lb <- data.frame(id = st_pop$id, param = "ALT",
  base = rep(c("N", "H"), 4L), post = rep(c("H", "N", "N", "N"), 2L))
drop_strata <- function(x) {
  x <- x[x$context != "design:strata",
    setdiff(names(x), c("strata1", "strata1_level"))]
  rownames(x) <- NULL
  x
}
st_ae <- ard_ae(st_ev, st_pop, by = "arm", strata = "sex", subject = "id",
  soc = "soc", pt = "pt")
st_shift <- ard_lab_shift(st_lb, st_pop, by = "arm", strata = "sex",
  subject = "id", parameter = "param", baseline = "base",
  post_baseline = "post")
st_ae_tab <- tbl_ae(st_ae)
# An ARD subset to a later stratum still builds (stratum ranks may have gaps).
st_female <- subset(st_ae, is.na(strata1_level) | strata1_level == "F")
expect_identical(sum(startsWith(tbl_ae(st_female)$table_body$label, "sex:")), 1L)
st_shift_tab <- tbl_lab_shift(st_shift)
for (s in levels(st_pop$sex)) {
  p <- st_pop[st_pop$sex == s, ]
  one_ae <- ard_ae(st_ev[st_ev$id %in% p$id, ], p, by = "arm",
    subject = "id", soc = "soc", pt = "pt")
  one_shift <- ard_lab_shift(st_lb[st_lb$id %in% p$id, ], p, by = "arm",
    subject = "id", parameter = "param", baseline = "base",
    post_baseline = "post")
  expect_equal(drop_strata(st_ae[st_ae$strata1_level %in% s, ]), one_ae)
  expect_equal(drop_strata(st_shift[st_shift$strata1_level %in% s, ]),
    one_shift)
  for (tab in list(list(st_ae_tab, tbl_ae(one_ae)),
    list(st_shift_tab, tbl_lab_shift(one_shift)))) {
    body <- tab[[1L]]$table_body
    head <- which(body$label == paste("sex:", s))
    block <- body$label[head + seq_len(nrow(tab[[2L]]$table_body))]
    expect_identical(block,
      paste0(strrep("\u00a0", 4L), tab[[2L]]$table_body$label))
  }
}
cells <- trace_ard(st_ae_tab)
f_rows <- cells$row > which(st_ae_tab$table_body$label == "sex: F")
expect_true(all(cells$strata1_level[f_rows] == "F"))
expect_true(all(cells$strata1_level[!f_rows] == "M"))
expect_error(ard_ae(transform(st_ev, sex = "F"), st_pop, by = "arm",
  strata = "sex", subject = "id", soc = "soc", pt = "pt"),
  "must agree with `population`")
