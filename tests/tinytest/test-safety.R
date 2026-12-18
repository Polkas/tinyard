# Safety tables: ard_ae()/ard_lab_shift() compute, tbl_ae()/tbl_lab_shift()
# only display the ARD.
safety_ard_parity <- function(actual, expected) {
  qc <- compare_ard(actual, expected, tolerance = 1e-10)
  expect_identical(unname(vapply(qc, nrow, integer(1))), c(0L, 0L, 0L))
}

safety_values <- function(ard, arm, contexts, stat) {
  rows <- subset(ard, group_level == arm & stat_name == stat)
  i <- match(contexts, rows$context)
  expect_false(anyNA(i))
  rows$stat_value[i]
}

safety_shuffle <- function(ard) {
  i <- seq_len(nrow(ard))
  ard[c(rev(i[i %% 2L == 0L]), i[i %% 2L == 1L]), ]
}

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
expect_identical(tab$ard, tinyard:::.ard_drop_design(graded))

# Design rows: one group row set per arm and one order row per table row.
groups <- subset(graded, context == "design:group")
expect_identical(groups$group_level, rep(c("A", "B"), each = 2L))
expect_identical(groups$stat_name, rep(c("order", "N"), 2L))
expect_equal(groups$stat_value, c(1, 2, 2, 2))
order <- subset(graded, stat_name == "order" & is.na(group_var))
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
expect_error(tbl_ae(tinyard:::.ard_drop_design(graded)), "ard_ae")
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
missing_n <- with(graded, which(group_level %in% "B" & context == rash &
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
expect_identical(ae_ard, ard_ae(events, "arm", "id", "soc", "pt",
  safety_pop, "frequency", "grade"))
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
  difference = TRUE, reference = "Control")
reference <- subset(diff_ard, context == "design:group" &
  stat_name == "reference")
expect_equal(reference$stat_value, c(1, 0, 0))
safety_ard_parity(tinyard:::.ard_drop_design(
  diff_ard[!startsWith(diff_ard$context, "difference:"), ]),
  tinyard:::.ard_drop_design(ae_ard))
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
  safety_values(diff_ard, "Active vs Control",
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
  safety_values(newcombe, "Active vs Control",
    paste0("difference:", rash_grades[[2L]]), stat)
}, numeric(1))
expect_true(all(abs(actual_newcombe - hybrid) <= 1e-10))
nc_tab <- tbl_ae(newcombe)
expect_true(any(grepl("Newcombe hybrid score", nc_tab$meta$footnotes,
  fixed = TRUE)))
expect_true(any(grepl("90% CI", nc_tab$meta$footnotes, fixed = TRUE)))
expect_true(grepl("^Difference \\(90% CI\\)", nc_tab$meta$headers[["diff_2"]]))
empty_ae <- subset(newcombe, group_level == "Empty vs Control" &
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
lab_order <- subset(cat_shift, stat_name == "order" & is.na(group_var))
expect_identical(lab_order$variable, rep("ALT", 16L))
expect_identical(lab_order$stat_label[[1L]], "LOW -> LOW")
lab_tab <- tbl_lab_shift(cat_shift)
expect_identical(lab_tab$table_body$label[1:2], c("ALT", "LOW -> LOW"))
expect_identical(lab_tab$table_body$row_type[1:2], c("label", "level"))
expect_identical(lab_tab$table_body$stat_1[1:2], c("", "0 (0.0%)"))
expect_identical(lab_tab$ard, tinyard:::.ard_drop_design(cat_shift))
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
missing_p <- with(lab_ard, which(group_level %in% "Active" &
  context == "shift:3:ALT6:Normal-" & stat_name == "p"))
expect_error(tbl_lab_shift(lab_ard[-missing_p, ]), "lacks results")

# Empty lab shift keeps the parameter column for its single heading.
lab_args$data <- labs[FALSE, ]
empty_ard <- do.call(ard_lab_shift, lab_args)
empty_order <- subset(empty_ard, stat_name == "order" & is.na(group_var))
expect_identical(empty_order$variable, "param")
expect_identical(empty_order$context, "lab:empty")
empty_lab <- tbl_lab_shift(empty_ard)
expect_identical(empty_lab$table_body$label, "No parameters to summarize")
expect_identical(empty_lab$table_body$variable, "param")
expect_identical(unname(empty_lab$meta$Ns), unname(arm_n))
expect_identical(nrow(empty_lab$ard), 0L)
